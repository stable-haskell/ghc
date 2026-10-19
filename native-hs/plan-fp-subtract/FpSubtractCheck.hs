-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic typed source and full physical-plan checks, not capture oracles.
-- Pinned GHC strict compilation needs this directory, plan-model, jstg-ast,
-- jstg-reader, jstg-lowerer and worker-encoder; base only.
-- Haskell execution and fresh original native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Bits ((.&.), xor)
import Data.Either (isLeft)
import Data.Int (Int32, Int64)
import Data.Word (Word32, Word64)
import FpSubtract (projectFpSubtractPlan)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Lane = F32 | F64 deriving (Eq, Show)
lanes :: [Lane]
lanes = [F32,F64]
representation :: Lane -> String
representation F32 = "float"
representation F64 = "double"
operation :: Lane -> String
operation F32 = "minusFloat#"
operation F64 = "-##"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawSub" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, leftID, rightID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawSub" Nothing Nothing
leftID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
rightID = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
formal :: Lane -> AstIdent -> AstBinder
formal lane ident = AstBinder ident [AstRep (representation lane)] Nothing
body :: Lane -> AstExpr
body lane = AstOp (PrimOp (operation lane)) [AstVar leftID,AstVar rightID] [AstRep (representation lane)] Nothing
document :: Lane -> AstDoc
document lane = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal lane leftID,formal lane rightID] (body lane)
      (Just [AstRep (representation lane)]) Nothing)]] [] [] []
project :: AstDoc -> Either String Plan
project = projectFpSubtractPlan wanted method docHash sourceHash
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
changeAllIDs :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
changeAllIDs change = mapRhs transform
  where
    transform rhs@AstClosure {closureBody = AstOp op [AstVar left,AstVar right] reps tycon} =
      rhs {closureArgs = [b {binderIdent = change (binderIdent b)} | b <- closureArgs rhs],
           closureBody = AstOp op [AstVar (change left),AstVar (change right)] reps tycon}
    transform other = other

expectedCode :: Lane -> [Op]
expectedCode lane =
  [OLabel "entry" [0,1]]
  ++ [OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4]
  ++ [OLLoad 4,OLdcLong (if lane == F32 then 2147483648 else -9223372036854775808),OLXor,OLStore 4]
  ++ (if lane == F32 then
       [OLLoad 2,OL2I,OIntBitsToFloat,OLLoad 4,OL2I,OIntBitsToFloat,OFAdd,
        OFloatToRawIntBits,OI2L,OLdcLong 4294967295,OLAnd,OLStore 6]
      else [OLLoad 2,OLongBitsToDouble,OLLoad 4,OLongBitsToDouble,ODAdd,ODoubleToRawLongBits,OLStore 6])
  ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 6,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String,Bool)]
positiveChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " exact ordered serialized operations", accepted doc (\p -> pCode p == expectedCode lane))
      ,(show lane ++ " codec/layout", accepted doc (\p -> roundTrip p && pReserved p == exactReserved
          && pSlots p == [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong,SlotDecl 6 2 TyLong]
          && length (pCode p) == (if lane == F32 then 34 else 29)))
      ,(show lane ++ " provenance/recorded target", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawSub" "v"
          && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
          && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV14))
      ,(show lane ++ " optional top ordinal present0", accepted
          (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) doc) roundTrip)
      ,(show lane ++ " maximum top ordinal", accepted
          (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 2147483647}}) doc) roundTrip)
      ,(show lane ++ " complete formal names not guessed", accepted
          (changeAllIDs (\i -> i {identName = "different_" ++ identName i}) doc) roundTrip)
      ,(show lane ++ " same short formal name distinct ordinals", accepted
          (changeAllIDs (\i -> i {identName = "same"}) doc) roundTrip)
      ,(show lane ++ " maximum right formal ordinal", accepted
          (changeAllIDs (\i -> if i == rightID then i {identOrdinal = Just 2147483647} else i) doc) roundTrip)
      ,(show lane ++ " current marker", accepted (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; _ -> error "closure mutation expected AstClosure") doc) roundTrip)
      ,(show lane ++ " exported true", accepted (mapTop (\b -> b {binderExported = Just True}) doc) roundTrip)
      ,(show lane ++ " maximum canonical method", case projectFpSubtractPlan wanted
          (method {msName = "b2147483647"}) docHash sourceHash doc of Right p -> roundTrip p; Left _ -> False)
      ,(show lane ++ " uppercase hashes", case projectFpSubtractPlan wanted method
          (replicate 64 'A') (replicate 64 'B') doc of Right p -> roundTrip p; Left _ -> False)]
      where doc = document lane

identityMutations :: [(String,AstIdent -> AstIdent)]
identityMutations =
  [("entity",\i -> i {identEntity = TyconEntity}),("namespace",\i -> i {identNamespace = "f"})
  ,("parent",\i -> i {identParent = Just ""}),("unit",\i -> i {identUnit = Just "other"})
  ,("module",\i -> i {identModule = Just "Elsewhere"}),("name",\i -> i {identName = "alias"})
  ,("absent ordinal",\i -> i {identOrdinal = Nothing}),("different ordinal",\i -> i {identOrdinal = Just 9})
  ,("negative ordinal",\i -> i {identOrdinal = Just (-1)}),("overflow ordinal",\i -> i {identOrdinal = Just 2147483648})]

refusalChecks :: [(String,Bool)]
refusalChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " operand fullID " ++ side ++ label,isLeft (project
          (setBody (AstOp (PrimOp (operation lane)) operands reps Nothing) doc)))
        | (label,change) <- identityMutations
        ,(side,operands) <- [("left ",[AstVar (change leftID),AstVar rightID]),("right ",[AstVar leftID,AstVar (change rightID)])]]
      ++ [(show lane ++ " same malformed formal/operand " ++ label,isLeft (project (changeAllIDs change doc)))
          | (label,change) <- identityMutations, not (elem label ["name","different ordinal"])]
      ++ [(show lane ++ " top identity " ++ label,isLeft (project (mapTop (\b -> b {binderIdent = change topID}) doc)))
          | (label,change) <- identityMutations, not (elem label ["absent ordinal","different ordinal"])]
      ++ [(show lane ++ " envelope " ++ label,isLeft (project changed)) | (label,changed) <-
        [("missing worker",doc {astItems = []})
        ,("duplicate worker",doc {astItems = astItems doc ++ astItems doc})
        ,("top ordinal ambiguity",doc {astItems = astItems doc ++ astItems (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) doc)})
        ,("string alias",doc {astItems = [AstString (AstBinder topID [AstRep "lifted"] (Just False)) "00"]})
        ,("wrong module",doc {astModule = "Other"}),("wrong unit",doc {astUnit = "other"}),("wrong version",doc {astVersion = "2.1"})
        ,("top not lifted",mapTop (\b -> b {binderReps = reps}) doc)
        ,("top exported absent",mapTop (\b -> b {binderExported = Nothing}) doc)
        ,("formal exported",mapFormal (\b -> b {binderExported = Just False}) doc)
        ,("empty complete formal names",changeAllIDs (\i -> i {identName = ""}) doc)
        ,("formal name bound",changeAllIDs (\i -> i {identName = replicate 1048577 'x'}) doc)
        ,("qualified formal aliases",changeAllIDs (\i -> i {identUnit = Just "main",identModule = Just "Main"}) doc)
        ,("formal wrong rep",mapFormal (\b -> b {binderReps = [AstRep "word"]}) doc)
        ,("formal multi rep",mapFormal (\b -> b {binderReps = reps ++ reps}) doc)
        ,("closure wrong rep",mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word"]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("closure missing rep",mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Nothing}; _ -> error "closure mutation expected AstClosure") doc)
        ,("zero formals",mapRhs (\case r@AstClosure {} -> r {closureArgs = []}; _ -> error "closure mutation expected AstClosure") doc)
        ,("unary",mapRhs (\case r@AstClosure {} -> r {closureArgs = [formal lane leftID]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("third dummy",mapRhs (\case r@AstClosure {} -> r {closureArgs = [formal lane leftID,formal lane rightID,formal lane rightID]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("duplicate formals",mapRhs (\case r@AstClosure {} -> r {closureArgs = [formal lane leftID,formal lane leftID]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("swapped operands",setBody (AstOp (PrimOp (operation lane)) [AstVar rightID,AstVar leftID] reps Nothing) doc)
        ,("same operands",setBody (AstOp (PrimOp (operation lane)) [AstVar leftID,AstVar leftID] reps Nothing) doc)
        ,("zero operands",setBody (AstOp (PrimOp (operation lane)) [] reps Nothing) doc)
        ,("capture",mapRhs (\case r@AstClosure {} -> r {closureFree = [leftID]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("updatable",mapRhs (\case r@AstClosure {} -> r {closureUpdate = "updatable"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("dead end",mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; _ -> error "closure mutation expected AstClosure") doc)
        ,("false dead_end present",mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just False}; _ -> error "closure mutation expected AstClosure") doc)
        ,("CAF context",mapRhs (\case r@AstClosure {} -> r {closureCcs = "caf"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("singleton context",mapRhs (\case r@AstClosure {} -> r {closureCcs = "singleton"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("unknown context",mapRhs (\case r@AstClosure {} -> r {closureCcs = "unknown"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("tick",setBody (AstTick "source" (body lane)) doc)
        ,("call",setBody (AstApp topID [AstVar leftID,AstVar rightID]) doc)
        ,("let",setBody (AstLet False [] (body lane)) doc)
        ,("case",setBody (AstCase (body lane) (formal lane leftID) (PrimAlt (AstRep (representation lane))) []) doc)
        ,("literal body",setBody (AstLit (FloatBits "00000000")) doc)
        ,("literal operand",setBody (AstOp (PrimOp (operation lane)) [AstVar leftID,AstLitArg (FloatBits "00000000")] reps Nothing) doc)
        ,("foreign",setBody (AstOp (PrimCall "unit" (operation lane)) [AstVar leftID,AstVar rightID] reps Nothing) doc)
        ,("wrong result",setBody (AstOp (PrimOp (operation lane)) [AstVar leftID,AstVar rightID] [AstRep "word"] Nothing) doc)
        ,("result tycon",setBody (AstOp (PrimOp (operation lane)) [AstVar leftID,AstVar rightID] reps (Just topID)) doc)
        ,("empty group",doc {astItems = [AstBindGroup True []]})
        ,("malformed nonrecursive group",doc {astItems = [AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems doc] ++ concat [bs | AstBindGroup _ bs <- astItems doc])]})
        ,("selection suffix bounded",doc {astItems = astItems doc ++ replicate 65537 (AstString (AstBinder (topID {identName = "other"}) [AstRep "addr"] (Just False)) "")})]]
      ++ [(show lane ++ " other op " ++ name,isLeft (project
          (setBody (AstOp (PrimOp name) [AstVar leftID,AstVar rightID] reps Nothing) doc)))
          | name <- ["plusFloat#","+##","minusDouble#","timesFloat#","*##","negateFloat#","negateDouble#","fabsFloat#","fabsDouble#",
              "castFloatToWord32#","castWord32ToFloat#","castDoubleToWord64#","castWord64ToDouble#",if lane == F32 then "-##" else "minusFloat#"]]
      ++ [(show lane ++ " target " ++ label,isLeft (projectFpSubtractPlan wanted changed docHash sourceHash doc))
          | (label,changed) <- [("bankX",method {msBankX = 1}),("bankY",method {msBankY = 0}),("owner",method {msOwner = "Other"}),
              ("leading0",method {msName = "b00"}),("overflow",method {msName = "b2147483648"}),("nonASCII",method {msName = "b١"})]]
      ++ [(show lane ++ " bad doc hash",isLeft (projectFpSubtractPlan wanted method "short" sourceHash doc))
         ,(show lane ++ " bad source hash",isLeft (projectFpSubtractPlan wanted method docHash "short" doc))
         ,(show lane ++ " wrong wanted ns",isLeft (projectFpSubtractPlan (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where doc = document lane
            reps = [AstRep (representation lane)]

-- A physical operand stack, long locals and two input banks. The emitter
-- uses ADD after raw right-sign inversion; the reference below uses (-).
data Value = Fiber | Bank | Count Integer | Word Int64 | IntPart Int32 | Single Float | Wide Double
physical :: Plan -> Word64 -> Word64 -> Maybe Word64
physical plan left right = fromIntegral <$> go (pCode plan) [] [] (fromIntegral left)
  where
    go :: [Op] -> [Value] -> [(Int,Int64)] -> Int64 -> Maybe Int64
    go [OIReturn] [Count 2] _ result = Just result
    go (OLabel _ _ : rest) stack locals result = go rest stack locals result
    go (OALoad 1 : rest) stack locals result = go rest (Fiber:stack) locals result
    go (OGetField : rest) (Fiber:stack) locals result = go rest (Bank:stack) locals result
    go (OLdcInt n : rest) stack locals result = go rest (Count n:stack) locals result
    go (OLALoad : rest) (Count 0:Bank:stack) locals result = go rest (Word result:stack) locals result
    go (OLALoad : rest) (Count 1:Bank:stack) locals result = go rest (Word (fromIntegral right):stack) locals result
    go (OLdcLong n : rest) stack locals result = go rest (Word (fromInteger n):stack) locals result
    go (OLStore slot : rest) (Word n:stack) locals result = go rest stack ((slot,n):filter ((/=slot).fst) locals) result
    go (OLLoad slot : rest) stack locals result = do
      n <- lookup slot locals
      go rest (Word n:stack) locals result
    go (OLXor : rest) (Word b:Word a:stack) locals result = go rest (Word (xor a b):stack) locals result
    go (OLAnd : rest) (Word b:Word a:stack) locals result = go rest (Word ((.&.) a b):stack) locals result
    go (OL2I : rest) (Word n:stack) locals result = go rest (IntPart (fromIntegral n):stack) locals result
    go (OIntBitsToFloat : rest) (IntPart n:stack) locals result = go rest (Single (castWord32ToFloat (fromIntegral n)):stack) locals result
    go (OFloatToRawIntBits : rest) (Single n:stack) locals result = go rest (IntPart (fromIntegral (castFloatToWord32 n)):stack) locals result
    go (OI2L : rest) (IntPart n:stack) locals result = go rest (Word (fromIntegral n):stack) locals result
    go (OLongBitsToDouble : rest) (Word n:stack) locals result = go rest (Wide (castWord64ToDouble (fromIntegral n)):stack) locals result
    go (ODoubleToRawLongBits : rest) (Wide n:stack) locals result = go rest (Word (fromIntegral (castDoubleToWord64 n)):stack) locals result
    go (OFAdd : rest) (Single b:Single a:stack) locals result = go rest (Single (a+b):stack) locals result
    go (ODAdd : rest) (Wide b:Wide a:stack) locals result = go rest (Wide (a+b):stack) locals result
    go (OLAStore : rest) (Word n:Count 0:Bank:stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

reference :: Lane -> Word64 -> Word64 -> Word64
reference F32 left right = fromIntegral (castFloatToWord32
  (castWord32ToFloat (fromIntegral left :: Word32) - castWord32ToFloat (fromIntegral right :: Word32)))
reference F64 left right = castDoubleToWord64 (castWord64ToDouble left - castWord64ToDouble right)
nanBits :: Lane -> Word64 -> Bool
nanBits F32 word = let n = toInteger word; low = mod n 4294967296
  in mod (div low 8388608) 256 == 255 && mod low 8388608 /= 0
nanBits F64 word = let n = toInteger word
  in mod (div n 4503599627370496) 2048 == 2047 && mod n 4503599627370496 /= 0
agrees :: Lane -> Word64 -> Word64 -> Word64 -> Bool
agrees lane left right result
  | nanBits lane expected = nanBits lane result && (lane == F64 || result <= 4294967295)
  | otherwise = result == expected
  where expected = reference lane left right

fixturePairs :: Lane -> [(Word64,Word64)]
fixturePairs F32 = [(0x0,0x0)
  ,(0x0,0x80000000)
  ,(0x80000000,0x0)
  ,(0x80000000,0x80000000)
  ,(0x3f800000,0x40000000)
  ,(0x40000000,0x3f800000)
  ,(0xbf800000,0x40000000)
  ,(0x40000000,0xbf800000)
  ,(0x3f800000,0x3f800000)
  ,(0xbf800000,0xbf800000)
  ,(0x1,0x0)
  ,(0x807fffff,0x80800000)
  ,(0x800000,0x7fffff)
  ,(0x7fffff,0x800000)
  ,(0x800000,0x1)
  ,(0x80800000,0x80000001)
  ,(0x4b800000,0xbf800000)
  ,(0x4b800001,0x3f800000)
  ,(0xcb800000,0x3f800000)
  ,(0x7f7fffff,0xff7fffff)
  ,(0xff7fffff,0x7f7fffff)
  ,(0x7f800000,0x7f800000)
  ,(0x7f800000,0xff800000)
  ,(0xff800000,0x7f800000)
  ,(0x3f800000,0x7f800000)
  ,(0x7fc12345,0x3f800000)
  ,(0x3f800000,0xffc12345)
  ,(0x7f800001,0x3f800000)
  ,(0x3f800000,0xff800001)
  ,(0x7fc12345,0x7f800001)
  ,(0xffc12345,0xff800001)
  ,(0x1,0x80000001)]
fixturePairs F64 = [(0x0,0x0)
  ,(0x0,0x8000000000000000)
  ,(0x8000000000000000,0x0)
  ,(0x8000000000000000,0x8000000000000000)
  ,(0x3ff0000000000000,0x4000000000000000)
  ,(0x4000000000000000,0x3ff0000000000000)
  ,(0xbff0000000000000,0x4000000000000000)
  ,(0x4000000000000000,0xbff0000000000000)
  ,(0x3ff0000000000000,0x3ff0000000000000)
  ,(0xbff0000000000000,0xbff0000000000000)
  ,(0x1,0x0)
  ,(0x800fffffffffffff,0x8010000000000000)
  ,(0x0010000000000000,0x000fffffffffffff)
  ,(0x000fffffffffffff,0x0010000000000000)
  ,(0x0010000000000000,0x1)
  ,(0x8010000000000000,0x8000000000000001)
  ,(0x4340000000000000,0xbff0000000000000)
  ,(0x4340000000000001,0x3ff0000000000000)
  ,(0xc340000000000000,0x3ff0000000000000)
  ,(0x7fefffffffffffff,0xffefffffffffffff)
  ,(0xffefffffffffffff,0x7fefffffffffffff)
  ,(0x7ff0000000000000,0x7ff0000000000000)
  ,(0x7ff0000000000000,0xfff0000000000000)
  ,(0xfff0000000000000,0x7ff0000000000000)
  ,(0x3ff0000000000000,0x7ff0000000000000)
  ,(0x7ff8123456789abc,0x3ff0000000000000)
  ,(0x3ff0000000000000,0xfff8123456789abc)
  ,(0x7ff0000000000001,0x3ff0000000000000)
  ,(0x3ff0000000000000,0xfff0000000000001)
  ,(0x7ff8123456789abc,0x7ff0000000000001)
  ,(0xfff8123456789abc,0xfff0000000000001)
  ,(0x1,0x8000000000000001)]
edges :: Lane -> [Word64]
edges F32 = [0,0x80000000,1,0x80000001,0x007fffff,0x807fffff,0x00800000,0x80800000,
  0x3f800000,0xbf800000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,0x7fc12345,0xffc12345,0x7f800001,0xff800001]
edges F64 = [0,0x8000000000000000,1,0x8000000000000001,0x000fffffffffffff,0x800fffffffffffff,
  0x0010000000000000,0x8010000000000000,0x3ff0000000000000,0xbff0000000000000,
  0x7fefffffffffffff,0xffefffffffffffff,0x7ff0000000000000,0xfff0000000000000,
  0x7ff8123456789abc,0xfff8123456789abc,0x7ff0000000000001,0xfff0000000000001]
modelPairs :: Lane -> [(Word64,Word64)]
modelPairs lane = fixturePairs lane ++ [(a,b) | a <- edges lane,b <- edges lane]
  ++ take 64 (zip (map fromInteger (iterate next 123456789)) (map fromInteger (iterate next 987654321)))
  where next n = mod (n*6364136223846793005+1442695040888963407) 18446744073709551616

modelChecks :: [(String,Bool)]
modelChecks =
  [(show lane ++ " complete physical/direct subtraction " ++ show (left,right),accepted (document lane)
      (\p -> maybe False (agrees lane left right) (physical p left right)))
    | lane <- lanes,(left,right) <- modelPairs lane]
  ++ [("F32 high carrier bits " ++ show (left,right),accepted (document F32)
       (\p -> maybe False (agrees F32 left right) (physical p left right)))
       | (left,right) <- [(0xffffffffbf800000,0xffffffff40000000),(0xffffffff80000000,0)]]

mutationChecks :: [(String,Bool)]
mutationChecks = concatMap checks lanes
  where
    checks lane = case project (document lane) of
      Left _ -> [(show lane ++ " base must admit",False)]
      Right p ->
        [(show lane ++ " old typed gate " ++ g,isLeft (validatePlan (gate g p))) | g <- [planGate,planGateV11,planGateV12,planGateV13]]
        ++ [(show lane ++ " old raw gate " ++ g,isLeft (parseJson (encodePlan (gate g p)) >>= decodePlan)) | g <- [planGate,planGateV11,planGateV12,planGateV13]]
        ++ [(show lane ++ " unknown raw gate",isLeft (parseJson (encodePlan (gate "native-plan-future" p)) >>= decodePlan))
           ,(show lane ++ " reserved slots",isLeft (validatePlan (p {pReserved = []})))
           ,(show lane ++ " overlapping slots",isLeft (validatePlan (p {pSlots = [SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})))
           ,(show lane ++ " uninitialized local",isLeft (validatePlan (transform (\o -> if o == OLLoad 2 then OLLoad 8 else o) p)))
           ,(show lane ++ " RETURN0",isLeft (validatePlan (p {pCode = take (length (pCode p)-2) (pCode p) ++ [OLdcInt 0,OIReturn]})))
           ,(show lane ++ " op cap",isLeft (validatePlan (p {pCode = pCode p ++ replicate 65 (OLdcLong 0)})))
           ,(show lane ++ " missing sign inversion",discriminates lane (segment 11 4 [] p))
           ,(show lane ++ " wrong sign mask",discriminates lane (segment 11 4 [OLLoad 4,OLdcLong 1,OLXor,OLStore 4] p))
           ,(show lane ++ " left sign inversion",discriminates lane (segment 11 4 [OLLoad 2,OLdcLong (sign lane),OLXor,OLStore 2] p))
           ,(show lane ++ " reversed input banks",discriminates lane (segment 3 1 [OLdcInt 1] (segment 8 1 [OLdcInt 0] p)))]
        ++ if lane == F32 then
          [("F32 missing zeroextension",discriminates lane (transform (\o -> if o == OLdcLong 4294967295 then OLdcLong (-1) else o) p))
          ,("F32 wrong return mask",discriminates lane (transform (\o -> if o == OLdcLong 4294967295 then OLdcLong 2147483647 else o) p))
          ,("F32 nonadjacent input conversion",isLeft (validatePlan (segment 16 0 [OLdcInt 0] p)))
          ,("F32 nonadjacent output conversion",isLeft (validatePlan (segment 23 0 [OLdcInt 0] p)))]
          else []
    sign F32 = 2147483648
    sign F64 = -9223372036854775808
    gate name p = p {pAdmission = (pAdmission p) {aGate = name}}
    transform f p = p {pCode = map f (pCode p)}
    segment start count replacement p = p {pCode = take start (pCode p) ++ replacement ++ drop (start+count) (pCode p)}
    discriminates lane p = any (\(left,right) -> maybe True (not . agrees lane left right) (physical p left right)) (fixturePairs lane)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("FP subtraction: " ++ show (length checks) ++ " controls passed")
    else exitFailure
