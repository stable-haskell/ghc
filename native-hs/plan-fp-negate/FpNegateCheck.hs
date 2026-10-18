-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic typed-source and physical-plan checks, not capture oracles.
-- Compile with the pinned GHC -Wall -Werror -hide-all-packages -package base,
-- importing this directory, plan-model, jstg-ast, jstg-reader, jstg-lowerer
-- and worker-encoder. Main runs without a frontend or JVM. Actual compilation,
-- checker execution and fresh fixture native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Bits ((.&.), (.|.), xor)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word32, Word64)
import FpNegate (projectFpNegatePlan)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Lane = F32 | F64 deriving (Eq, Show)

lanes :: [Lane]
lanes = [F32, F64]
representation :: Lane -> String
representation F32 = "float"
representation F64 = "double"
operation :: Lane -> String
operation F32 = "negateFloat#"
operation F64 = "negateDouble#"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawNegate" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawNegate" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: Lane -> AstBinder
formal lane = AstBinder formalID [AstRep (representation lane)] Nothing
body :: Lane -> AstExpr
body lane = AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep (representation lane)] Nothing
document :: Lane -> AstDoc
document lane = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal lane] (body lane)
      (Just [AstRep (representation lane)]) Nothing)]] [] [] []
project :: AstDoc -> Either String Plan
project = projectFpNegatePlan wanted method docHash sourceHash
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
       F32 -> [OLLoad 2, OLdcLong 2147483648, OLXor, OLdcLong 4294967295, OLAnd, OLStore 4]
       F64 -> [OLLoad 2, OLdcLong (-9223372036854775808), OLXor, OLStore 4])
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " exact serialized operations", accepted doc (\p -> pCode p == expectedCode lane))
      ,(show lane ++ " codec and layout", accepted doc (\p -> roundTrip p
          && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
          && length (pCode p) == (if lane == F32 then 19 else 17)))
      ,(show lane ++ " provenance and actual target", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawNegate" "v"
          && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
          && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV11))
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
      ,(show lane ++ " maximum canonical method", case projectFpNegatePlan wanted
          (method {msName = "b2147483647"}) docHash sourceHash doc of
          Right plan -> roundTrip plan; Left _ -> False)
      ,(show lane ++ " uppercase hash contract", case projectFpNegatePlan wanted method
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
          (setBody (AstOp (PrimOp (operation lane)) [AstVar (change formalID)] reps Nothing) doc)))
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
        ,("literal argument", setBody (AstOp (PrimOp (operation lane)) [AstLitArg (FloatBits "00000000")] reps Nothing) doc)
        ,("foreign", setBody (AstOp (PrimCall "unit" (operation lane)) [AstVar formalID] reps Nothing) doc)
        ,("wrong result", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep "word"] Nothing) doc)
        ,("result tycon", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] reps (Just topID)) doc)
        ,("empty group", doc {astItems = [AstBindGroup True []]})
        ,("malformed nonrecursive group", doc {astItems = [AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems doc] ++ concat [bs | AstBindGroup _ bs <- astItems doc])]})
        ,("selection suffix exceeds bound", doc {astItems = astItems doc ++ replicate 65537 (AstString (AstBinder (topID {identName = "other"}) [AstRep "addr"] (Just False)) "")})]]
      ++ [(show lane ++ " unsupported op " ++ name, isLeft (project
          (setBody (AstOp (PrimOp name) [AstVar formalID] reps Nothing) doc)))
        | name <- ["negateInt#", "negateWord#", "fabsFloat#", "fabsDouble#", "plusFloat#", "+##",
            if lane == F32 then "negateDouble#" else "negateFloat#"]]
      ++ [(show lane ++ " target " ++ name, isLeft (projectFpNegatePlan wanted changed docHash sourceHash doc))
        | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
            ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
            ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
      ++ [(show lane ++ " bad document hash", isLeft (projectFpNegatePlan wanted method "short" sourceHash doc))
         ,(show lane ++ " bad source hash", isLeft (projectFpNegatePlan wanted method docHash "short" doc))
         ,(show lane ++ " wanted namespace", isLeft (projectFpNegatePlan
             (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where
        doc = document lane
        reps = [AstRep (representation lane)]

-- Execute the complete emitted LONG/bank traffic, with a real transient
-- operand stack and separate locals/word bank. This is not the source model.
data Value = Fiber | Bank | Count Integer | Word Int64 deriving (Eq, Show)
physical :: Plan -> Word64 -> Maybe Word64
physical plan input = fromIntegral <$> go (pCode plan) [] [] (fromIntegral input)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> Int64 -> Maybe Int64
    go [OIReturn] [Count 2] _ result = Just result
    go (OLabel _ _ : rest) stack locals result = go rest stack locals result
    go (OALoad 1 : rest) stack locals result = go rest (Fiber : stack) locals result
    go (OGetField : rest) (Fiber : stack) locals result = go rest (Bank : stack) locals result
    go (OLdcInt n : rest) stack locals result = go rest (Count n : stack) locals result
    go (OLALoad : rest) (Count 0 : Bank : stack) locals result = go rest (Word result : stack) locals result
    go (OLdcLong n : rest) stack locals result = go rest (Word (fromInteger n) : stack) locals result
    go (OLStore slot : rest) (Word n : stack) locals result = go rest stack ((slot,n) : filter ((/= slot) . fst) locals) result
    go (OLLoad slot : rest) stack locals result = do
      n <- lookup slot locals
      go rest (Word n : stack) locals result
    go (OLXor : rest) (Word right : Word left : stack) locals result = go rest (Word (left `xor` right) : stack) locals result
    go (OLAnd : rest) (Word right : Word left : stack) locals result = go rest (Word (left .&. right) : stack) locals result
    go (OLOr : rest) (Word right : Word left : stack) locals result = go rest (Word (left .|. right) : stack) locals result
    go (OLAStore : rest) (Word n : Count 0 : Bank : stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

nanBits :: Lane -> Word64 -> Bool
nanBits F32 word = let low = toInteger word `mod` 4294967296
  in low `div` 8388608 `mod` 256 == 255 && low `mod` 8388608 /= 0
nanBits F64 word = let n = toInteger word
  in n `div` 4503599627370496 `mod` 2048 == 2047 && n `mod` 4503599627370496 /= 0

-- Independent IEEE host operations, not XOR or a copy of the emitter.
-- Compare non-NaNs exactly. NaNs are observed ONLY as NaNs, matching the
-- explicit source-family convention, never as native raw payload/sign bits.
reference :: Lane -> Word64 -> Word64
reference F32 word = fromIntegral (castFloatToWord32 (negate (castWord32ToFloat (fromIntegral word :: Word32))))
reference F64 word = castDoubleToWord64 (negate (castWord64ToDouble word))
agrees :: Lane -> Word64 -> Word64 -> Bool
agrees lane input result
  | nanBits lane input = nanBits lane result && (lane == F64 || result <= 4294967295)
  | otherwise = reference lane input == result

edges :: Lane -> [Word64]
edges F32 = [0,0x80000000,1,0x80000001,0x007fffff,0x807fffff,0x00800000,0x80800000,
  0x3f800000,0xbf800000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
  0x7fc12345,0xffc12345,0x7f800001,0xff800001,0xffffffff00000000,0xffffffff80000000]
edges F64 = [0,0x8000000000000000,1,0x8000000000000001,0x000fffffffffffff,0x800fffffffffffff,
  0x0010000000000000,0x8010000000000000,0x3ff0000000000000,0xbff0000000000000,
  0x7fefffffffffffff,0xffefffffffffffff,0x7ff0000000000000,0xfff0000000000000,
  0x7ff8123456789abc,0xfff8123456789abc,0x7ff0000000000001,0xfff0000000000001]
samples :: Lane -> [Word64]
samples lane = edges lane ++ map fromInteger (take 256 (iterate next 123456789))
  where next n = (n * 6364136223846793005 + 1442695040888963407) `mod` 18446744073709551616

modelChecks :: [(String, Bool)]
modelChecks =
  [(show lane ++ " complete physical/IEEE " ++ show word, accepted (document lane)
      (\plan -> maybe False (agrees lane word) (physical plan word)))
    | lane <- lanes, word <- samples lane]

mutationChecks :: [(String, Bool)]
mutationChecks = concatMap checks lanes
  where
    checks lane = case project (document lane) of
      Left _ -> [(show lane ++ " base must admit", False)]
      Right plan ->
        [(show lane ++ " v1 gate refuses XOR", isLeft (validatePlan (gate planGate plan)))
        ,(show lane ++ " v1 raw gate refuses XOR", isLeft (parseJson (encodePlan (gate planGate plan)) >>= decodePlan))
        ,(show lane ++ " unknown gate refuses XOR", isLeft (parseJson (encodePlan (gate "native-plan-future" plan)) >>= decodePlan))
        ,(show lane ++ " reserved mutation refused", isLeft (validatePlan (plan {pReserved = []})))
        ,(show lane ++ " overlapping slots refused", isLeft (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
        ,(show lane ++ " uninitialized local refused", isLeft (validatePlan (change (\op -> if op == OLLoad 2 then OLLoad 8 else op) plan)))
        ,(show lane ++ " non-RETURN2 refused", isLeft (validatePlan (plan {pCode = take (length (pCode plan) - 2) (pCode plan) ++ [OLdcInt 0,OIReturn]})))
        ,(show lane ++ " XOR-to-OR semantic mutant", discriminates lane (change (\op -> if op == OLXor then OLOr else op) plan))
        ,(show lane ++ " wrong sign bit semantic mutant", discriminates lane (change (\op -> case op of
            OLdcLong n | n == 2147483648 || n == (-9223372036854775808) -> OLdcLong 1
            _ -> op) plan))]
        ++ if lane == F32 then
          [("F32 missing zeroextension semantic mutant", discriminates lane
            (plan {pCode = filter (\op -> op /= OLdcLong 4294967295 && op /= OLAnd) (pCode plan)}))]
          else []
    gate name plan = plan {pAdmission = (pAdmission plan) {aGate = name}}
    change transform plan = plan {pCode = map transform (pCode plan)}
    discriminates lane plan = any (\word -> maybe True (not . agrees lane word) (physical plan word)) (edges lane)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("FP negate: " ++ show (length checks) ++ " controls passed")
    else exitFailure
