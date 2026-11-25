-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Pure synthetic source/plan checks. No FP materialization is used even in
-- the oracle: independent Integer word-width laws require every raw bit,
-- including NaN payload/sign/signaling bits. A separate Int64 stack machine
-- executes the complete emitted bank/local/return traffic.
-- Build with pinned GHC -Wall -Werror -hide-all-packages -package base and
-- import dirs plan-fp-bitcast, plan-fp-negate, plan-model, jstg-ast,
-- jstg-reader, jstg-lowerer and worker-encoder. All Haskell execution and
-- original fixture capture/native/JAR qualification are UNRUN under HOLD.
module Main (main) where

import Data.Bits ((.&.), (.|.), xor)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import FpBitcast (projectFpBitcastPlan)
import FpNegate (projectFpNegatePlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Cast = FToW32 | W32ToF | DToW64 | W64ToD deriving (Eq, Show)
casts :: [Cast]
casts = [FToW32,W32ToF,DToW64,W64ToD]
row :: Cast -> (String, String, String, Int)
row FToW32 = ("castFloatToWord32#","float","word32",32)
row W32ToF = ("castWord32ToFloat#","word32","float",32)
row DToW64 = ("castDoubleToWord64#","double","word64",64)
row W64ToD = ("castWord64ToDouble#","word64","double",64)
inverse :: Cast -> Cast
inverse FToW32 = W32ToF
inverse W32ToF = FToW32
inverse DToW64 = W64ToD
inverse W64ToD = DToW64
width :: Cast -> Int
width cast = let (_,_,_,bits) = row cast in bits
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawCast" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawCast" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
document :: Cast -> AstDoc
document cast = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just True))
    (AstClosure "reentrant" "dont-care" [] [AstBinder formalID [AstRep input] Nothing]
      (AstOp (PrimOp name) [AstVar formalID] [AstRep output] Nothing)
      (Just [AstRep output]) Nothing)]] [] [] []
  where (name,input,output,_) = row cast
project :: AstDoc -> Either String Plan
project = projectFpBitcastPlan wanted method docHash sourceHash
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
mapBody :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
mapBody change = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureBody = change (closureBody rhs)}
    transform other = other
mapOperand :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
mapOperand change = mapBody transform
  where
    transform (AstOp op [AstVar ident] reps tycon) = AstOp op [AstVar (change ident)] reps tycon
    transform other = other
mapBothIDs :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
mapBothIDs change = mapOperand change . mapFormal (\b -> b {binderIdent = change (binderIdent b)})
replaceOp :: AstOperation -> AstExpr -> AstExpr
replaceOp op (AstOp _ args reps tycon) = AstOp op args reps tycon
replaceOp _ other = other
expectedCode :: Cast -> [Op]
expectedCode cast =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2,OLLoad 2]
  ++ (if width cast == 32 then [OLdcLong 4294967295,OLAnd] else [])
  ++ [OLStore 4,OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks casts
  where
    checks cast =
      [(show cast ++ " exact operation stream", accepted doc (\p -> pCode p == expectedCode cast))
      ,(show cast ++ " codec/slot/RETURN2 layout", accepted doc (\p -> roundTrip p
          && pReserved p == exactReserved && pSlots p == [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong]
          && length (pCode p) == (if width cast == 32 then 17 else 15)))
      ,(show cast ++ " uniform v1.1 provenance", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawCast" "v"
          && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
          && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV11))
      ,(show cast ++ " top present-zero ordinal", accepted (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) doc) roundTrip)
      ,(show cast ++ " maximum top ordinal", accepted (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 2147483647}}) doc) roundTrip)
      ,(show cast ++ " maximum formal ordinal", accepted (mapBothIDs (\i -> i {identOrdinal = Just 2147483647}) doc) roundTrip)
      ,(show cast ++ " local name not guessed", accepted (mapBothIDs (\i -> i {identName = "different"}) doc) roundTrip)
      ,(show cast ++ " current context", accepted (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; _ -> error "closure mutation expected AstClosure") doc) roundTrip)
      ,(show cast ++ " maximum method", case projectFpBitcastPlan wanted (method {msName = "b2147483647"}) docHash sourceHash doc of
          Right p -> roundTrip p; Left _ -> False)
      ,(show cast ++ " uppercase hashes retained", case projectFpBitcastPlan wanted method (replicate 64 'A') (replicate 64 'B') doc of
          Right p -> roundTrip p; Left _ -> False)
      ,(show cast ++ " negation lane refuses cast", isLeft (projectFpNegatePlan wanted method docHash sourceHash doc))]
      where doc = document cast

identityMutations :: [(String, AstIdent -> AstIdent)]
identityMutations =
  [("entity",\i -> i {identEntity = TyconEntity}),("namespace",\i -> i {identNamespace = "f"})
  ,("parent",\i -> i {identParent = Just ""}),("unit",\i -> i {identUnit = Just "other"})
  ,("module",\i -> i {identModule = Just "Other"}),("name",\i -> i {identName = "alias"})
  ,("missing ordinal",\i -> i {identOrdinal = Nothing}),("ordinal value",\i -> i {identOrdinal = Just 1})
  ,("negative ordinal",\i -> i {identOrdinal = Just (-1)}),("oversized ordinal",\i -> i {identOrdinal = Just 2147483648})]

refusalChecks :: [(String, Bool)]
refusalChecks = concatMap checks casts
  where
    checks cast =
      [(show cast ++ " operand fullID " ++ label, isLeft (project (mapOperand change doc))) | (label,change) <- identityMutations]
      ++ [(show cast ++ " matching invalid IDs " ++ label, isLeft (project (mapBothIDs change doc)))
        | (label,change) <- identityMutations, label `notElem` ["name","ordinal value"]]
      ++ [(show cast ++ " top identity " ++ label, isLeft (project (mapTop (\b -> b {binderIdent = change topID}) doc)))
        | (label,change) <- identityMutations, label `notElem` ["missing ordinal","ordinal value"]]
      ++ [(show cast ++ " wrong original cast " ++ show other, isLeft (project (mapBody (replaceOp (PrimOp otherName)) doc)))
        | other <- casts, other /= cast, let (otherName,_,_,_) = row other]
      ++ [(show cast ++ " shape " ++ label, isLeft (project changed)) | (label,changed) <-
        [("absent",doc {astItems = []})
        ,("duplicate",doc {astItems = astItems doc ++ astItems doc})
        ,("ordinal is not selection shortcut",doc {astItems = astItems doc ++ astItems (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) doc)})
        ,("string",doc {astItems = [AstString (AstBinder topID [AstRep "lifted"] (Just True)) "00"]})
        ,("empty group",doc {astItems = [AstBindGroup True []]})
        ,("bad nonrecursive group",doc {astItems = [AstBindGroup False (concat [bs ++ bs | AstBindGroup _ bs <- astItems doc])]})
        ,("selection suffix cap",doc {astItems = astItems doc ++ replicate 65537 (AstString (AstBinder (topID {identName = "other"}) [AstRep "addr"] (Just True)) "")})
        ,("header unit",doc {astUnit = "other"}),("header module",doc {astModule = "Other"}),("version",doc {astVersion = "2.1"})
        ,("top rep",mapTop (\b -> b {binderReps = [AstRep input]}) doc)
        ,("top exported",mapTop (\b -> b {binderExported = Nothing}) doc)
        ,("formal exported",mapFormal (\b -> b {binderExported = Just False}) doc)
        ,("same input/output",mapFormal (\b -> b {binderReps = [AstRep output]}) doc)
        ,("Int masquerade",mapFormal (\b -> b {binderReps = [AstRep "int"]}) doc)
        ,("zero args",mapRhs (\case r@AstClosure {} -> r {closureArgs = []}; _ -> error "closure mutation expected AstClosure") doc)
        ,("dummy second arg",mapRhs (\case r@AstClosure {} -> r {closureArgs = closureArgs r ++ closureArgs r}; _ -> error "closure mutation expected AstClosure") doc)
        ,("missing closure result",mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Nothing}; _ -> error "closure mutation expected AstClosure") doc)
        ,("wrong closure result",mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep input]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("capture",mapRhs (\case r@AstClosure {} -> r {closureFree = [formalID]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("updatable",mapRhs (\case r@AstClosure {} -> r {closureUpdate = "updatable"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("dead end",mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; _ -> error "closure mutation expected AstClosure") doc)
        ,("false dead end",mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just False}; _ -> error "closure mutation expected AstClosure") doc)
        ,("CAF",mapRhs (\case r@AstClosure {} -> r {closureCcs = "caf"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("singleton",mapRhs (\case r@AstClosure {} -> r {closureCcs = "singleton"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("unknown context",mapRhs (\case r@AstClosure {} -> r {closureCcs = "unknown"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("tick",mapBody (AstTick "source") doc)
        ,("call",mapBody (const (AstApp topID [AstVar formalID])) doc)
        ,("let",mapBody (AstLet False []) doc)
        ,("case",mapBody (\expression -> AstCase expression (AstBinder formalID [AstRep output] Nothing) (PrimAlt (AstRep output)) []) doc)
        ,("foreign",mapBody (replaceOp (PrimCall "unit" "castFloatToWord32#")) doc)
        ,("literal body",mapBody (const (AstLit (FloatBits "7f800001"))) doc)
        ,("literal arg",mapBody (\_ -> AstOp (PrimOp name) [AstLitArg (FloatBits "7f800001")] [AstRep output] Nothing) doc)
        ,("wrong body result",mapBody (\_ -> AstOp (PrimOp name) [AstVar formalID] [AstRep input] Nothing) doc)
        ,("result tycon",mapBody (\_ -> AstOp (PrimOp name) [AstVar formalID] [AstRep output] (Just topID)) doc)
        ,("numeric conversion",mapBody (replaceOp (PrimOp "float2Double#")) doc)
        ,("negate is not cast",mapBody (replaceOp (PrimOp "negateFloat#")) doc)]]
      ++ [(show cast ++ " wrong method " ++ label, isLeft (projectFpBitcastPlan wanted changed docHash sourceHash doc))
        | (label,changed) <- [("X",method {msBankX = 1}),("Y",method {msBankY = 0}),
            ("owner",method {msOwner = "Wrong"}),("b00",method {msName = "b00"}),
            ("overflow",method {msName = "b2147483648"}),("nonascii",method {msName = "b١"})]]
      ++ [(show cast ++ " doc hash",isLeft (projectFpBitcastPlan wanted method "short" sourceHash doc))
         ,(show cast ++ " source hash",isLeft (projectFpBitcastPlan wanted method docHash "short" doc))
         ,(show cast ++ " wanted namespace",isLeft (projectFpBitcastPlan (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where
        doc = document cast
        (name,input,output,_) = row cast

data Value = Fiber | Bank | Count Integer | Word Int64 deriving (Eq, Show)
physical :: Plan -> Word64 -> Maybe Word64
physical plan input = fromIntegral <$> go (pCode plan) [] [] (fromIntegral input)
  where
    go :: [Op] -> [Value] -> [(Int,Int64)] -> Int64 -> Maybe Int64
    go [OIReturn] [Count 2] _ result = Just result
    go (OLabel _ _ : rest) stack locals result = go rest stack locals result
    go (OALoad 1 : rest) stack locals result = go rest (Fiber : stack) locals result
    go (OGetField : rest) (Fiber : stack) locals result = go rest (Bank : stack) locals result
    go (OLdcInt n : rest) stack locals result = go rest (Count n : stack) locals result
    go (OLALoad : rest) (Count 0 : Bank : stack) locals result = go rest (Word result : stack) locals result
    go (OLdcLong n : rest) stack locals result = go rest (Word (fromInteger n) : stack) locals result
    go (OLLoad slot : rest) stack locals result = do
      n <- lookup slot locals
      go rest (Word n : stack) locals result
    go (OLStore slot : rest) (Word n : stack) locals result = go rest stack ((slot,n) : filter ((/= slot) . fst) locals) result
    go (OLAnd : rest) (Word right : Word left : stack) locals result = go rest (Word (left .&. right) : stack) locals result
    go (OLOr : rest) (Word right : Word left : stack) locals result = go rest (Word (left .|. right) : stack) locals result
    go (OLXor : rest) (Word right : Word left : stack) locals result = go rest (Word (left `xor` right) : stack) locals result
    go (OLAStore : rest) (Word n : Count 0 : Bank : stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

-- Independent unbounded arithmetic, no bitcast/FP host operation and no NaN
-- special case: the exact same raw-bit law applies to every pattern.
reference :: Cast -> Word64 -> Word64
reference cast word = fromInteger (toInteger word `mod` (2 ^ width cast))
edges :: Cast -> [Word64]
edges cast
  | width cast == 32 = [0,0x80000000,1,0x80000001,0x007fffff,0x807fffff,0x00800000,0x80800000,
      0x3f800000,0xbf800000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
      0x7fc12345,0xffc12345,0x7f800001,0xff800001,0xffffffff00000000,0xffffffff80000000]
  | otherwise = [0,0x8000000000000000,1,0x8000000000000001,0x000fffffffffffff,0x800fffffffffffff,
      0x0010000000000000,0x8010000000000000,0x3ff0000000000000,0xbff0000000000000,
      0x7fefffffffffffff,0xffefffffffffffff,0x7ff0000000000000,0xfff0000000000000,
      0x7ff8123456789abc,0xfff8123456789abc,0x7ff0000000000001,0xfff0000000000001]
samples :: Cast -> [Word64]
samples cast = edges cast ++ map fromInteger (take 256 (iterate next 123456789))
  where
    next :: Integer -> Integer
    next n = (n * 6364136223846793005 + 1442695040888963407) `mod` 18446744073709551616
modelChecks :: [(String,Bool)]
modelChecks = [(show cast ++ " exact all-bit model " ++ show word, accepted (document cast)
  (\plan -> physical plan word == Just (reference cast word))) | cast <- casts, word <- samples cast]
inverseChecks :: [(String,Bool)]
inverseChecks = [(show cast ++ " raw inverse including NaNs " ++ show word, case (project (document cast),project (document (inverse cast))) of
  (Right first,Right second) -> (physical first word >>= physical second) == Just (reference cast word)
  _ -> False) | cast <- casts, word <- take 18 (edges cast)]

mutationChecks :: [(String,Bool)]
mutationChecks = concatMap checks casts
  where
    checks cast = case project (document cast) of
      Left _ -> [(show cast ++ " base must admit",False)]
      Right plan ->
        [(show cast ++ " old-only v1.1 roundtrip retained", roundTrip plan && aGate (pAdmission plan) == planGateV11)
        ,(show cast ++ " unknown gate typed refuses", isLeft (validatePlan (gate "native-plan-future" plan)))
        ,(show cast ++ " reserved slots refuse", isLeft (validatePlan (plan {pReserved = []})))
        ,(show cast ++ " overlapping slots refuse", isLeft (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})))
        ,(show cast ++ " uninitialized source refuses", isLeft (validatePlan (change (\op -> if op == OLLoad 2 then OLLoad 8 else op) plan)))
        ,(show cast ++ " return zero refuses", isLeft (validatePlan (plan {pCode = take (length (pCode plan)-2) (pCode plan) ++ [OLdcInt 0,OIReturn]})))
        ,(show cast ++ " omitted w0 store refuses", isLeft (validatePlan (plan {pCode = filter (/= OLAStore) (pCode plan)})))
        ,(show cast ++ " quieting NaN mutant detected", discriminatesNaNs cast (insertBeforeStore [OLdcLong (if width cast == 32 then 4194304 else 2251799813685248),OLOr] plan))
        ,(show cast ++ " payload/signaling bit mutant detected", discriminatesNaNs cast (insertBeforeStore [OLdcLong 1,OLXor] plan))
        ,(show cast ++ " sign-clearing mutant detected", discriminatesNaNs cast (insertBeforeStore [OLdcLong (if width cast == 32 then 2147483647 else 9223372036854775807),OLAnd] plan))]
        ++ if width cast == 32 then
          [(show cast ++ " v1+AND raw refuses", isLeft (parseJson (encodePlan (gate planGate plan)) >>= decodePlan))
          ,(show cast ++ " v1+AND typed refuses", isLeft (validatePlan (gate planGate plan)))
          ,(show cast ++ " future+AND raw refuses", isLeft (parseJson (encodePlan (gate "native-plan-future" plan)) >>= decodePlan))
          ,(show cast ++ " omitted mask semantic mutant", discriminates cast
              (plan {pCode = filter (\op -> op /= OLdcLong 4294967295 && op /= OLAnd) (pCode plan)}))]
          else [(show cast ++ " old-only v1 structurally decodes future gate then refuses", case parseJson (encodePlan (gate "native-plan-future" plan)) >>= decodePlan of
            Right decoded -> isLeft (validatePlan decoded); Left _ -> False)]
    gate name plan = plan {pAdmission = (pAdmission plan) {aGate = name}}
    change transform plan = plan {pCode = map transform (pCode plan)}
    insertBeforeStore extra plan = plan {pCode = concatMap (\op -> if op == OLStore 4 then extra ++ [op] else [op]) (pCode plan)}
    discriminates cast plan = any (\word -> physical plan word /= Just (reference cast word)) (edges cast)
    discriminatesNaNs cast plan = any (\word -> physical plan word /= Just (reference cast word)) (drop 14 (take 18 (edges cast)))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ inverseChecks ++ mutationChecks
  mapM_ (\(label,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ label)) checks
  if and (map snd checks)
    then putStrLn ("FP bitcast: " ++ show (length checks) ++ " controls passed")
    else exitFailure
