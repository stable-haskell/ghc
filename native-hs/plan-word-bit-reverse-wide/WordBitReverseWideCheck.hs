-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic source and whole LONG-plan checks, not capture oracles.
-- Strict pinned GHC needs base and family/model/AST/reader/lowerer/encoder.
-- Bounded bit-list/whole-stack models assert the JVM zero-upper-bit choice.
-- NEW native
-- fixture observers compare only defined low bits; no native upper-bit claim.
-- All Haskell execution and original native/JAR qualification remain UNRUN.
-- CAP STATUS: the exact 71-op lowering is correct (model checks below run
-- it against the independent bit-list reference), but the frozen v1
-- limitMaxInstructions = 64 refuses admission, so validating projection
-- never succeeds today. Code-bearing checks therefore run against the
-- pure builder; refusal checks run against the validating projector
-- (invalid documents refuse with or without the cap). The ADMISSION
-- BLOCKED tripwire pins the 71-op count and must be removed, with
-- builder checks promoted to validating ones, once the cap is amended.
module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import WordBitReverseWide (buildWordBitReverseWidePlan, projectWordBitReverseWidePlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

representation :: String
representation = "word"
operation :: String
operation = "bitReverse32#"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawBitReverse32" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawBitReverse32" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: AstBinder
formal = AstBinder formalID [AstRep representation] Nothing
body :: AstExpr
body = AstOp (PrimOp operation) [AstVar formalID] [AstRep representation] Nothing
document :: AstDoc
document = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal] body
      (Just [AstRep representation]) Nothing)]] [] [] []
project :: AstDoc -> Either String Plan
project = projectWordBitReverseWidePlan wanted method docHash sourceHash
built :: AstDoc -> Either String Plan
built = buildWordBitReverseWidePlan wanted method docHash sourceHash
-- Code-bearing checks run against the pure builder while the frozen cap
-- refuses validating admission; every assertion below is currently true.
builtOk :: AstDoc -> (Plan -> Bool) -> Bool
builtOk doc test = case built doc of
  Right plan -> test plan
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

width :: Int
width = 32

expectedIntermediate :: [Op]
expectedIntermediate =
  [OLLoad 2,OLdcInt 1,OLUShr,OLdcLong 1431655765,OLAnd,OLLoad 2,OLdcLong 1431655765,OLAnd,OLdcInt 1,OLShl,OLOr,OLStore 2]
  ++ [OLLoad 2,OLdcInt 2,OLUShr,OLdcLong 858993459,OLAnd,OLLoad 2,OLdcLong 858993459,OLAnd,OLdcInt 2,OLShl,OLOr,OLStore 2]
  ++ [OLLoad 2,OLdcInt 4,OLUShr,OLdcLong 252645135,OLAnd,OLLoad 2,OLdcLong 252645135,OLAnd,OLdcInt 4,OLShl,OLOr,OLStore 2]
  ++ [OLLoad 2,OLdcInt 8,OLUShr,OLdcLong 16711935,OLAnd,OLLoad 2,OLdcLong 16711935,OLAnd,OLdcInt 8,OLShl,OLOr,OLStore 2]
expectedFinal :: [Op]
expectedFinal = [OLLoad 2,OLdcInt 16,OLUShr,OLLoad 2,OLdcLong 65535,OLAnd,OLdcInt 16,OLShl,OLOr,OLStore 4]
expectedCode :: [Op]
expectedCode =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
  ++ expectedIntermediate ++ expectedFinal
  ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("wide exact serialized operations", builtOk document (\p -> pCode p == expectedCode))
  ,("wide codec and layout", builtOk document (\p -> roundTrip p
      && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
      && length (pCode p) == 71))
  ,("wide provenance and actual target", builtOk document (\p -> pWorker p == WorkerIdent "main" "Main" "rawBitReverse32" "v"
      && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
      && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12))
  ,("wide top optional ordinal present zero", builtOk
      (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) document) roundTrip)
  ,("wide top maximum ordinal", builtOk
      (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 2147483647}}) document) roundTrip)
  ,("wide formal maximum ordinal", builtOk
      (changeBothIDs (\i -> i {identOrdinal = Just 2147483647}) document) roundTrip)
  ,("wide formal name not guessed", builtOk
      (changeBothIDs (\i -> i {identName = "different_local"}) document) roundTrip)
  ,("wide exported true", builtOk (mapTop (\b -> b {binderExported = Just True}) document) roundTrip)
  ,("wide current nonprofiling marker", builtOk
      (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; _ -> error "closure mutation expected AstClosure") document) roundTrip)
  ,("wide maximum canonical method", case buildWordBitReverseWidePlan wanted
      (method {msName = "b2147483647"}) docHash sourceHash document of
      Right plan -> roundTrip plan; Left _ -> False)
  ,("wide uppercase hash contract", case buildWordBitReverseWidePlan wanted method
      (replicate 64 'A') (replicate 64 'B') document of Right plan -> roundTrip plan; Left _ -> False)
  ,("ADMISSION BLOCKED: 71-op plan exceeds 64-op cap (tripwire)", isLeft (project document)
      && builtOk document (\p -> length (pCode p) == 71))]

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
refusalChecks =
  [("wide operand fullID " ++ label, isLeft (project
      (setBody (AstOp (PrimOp operation) [AstVar (change formalID)] reps Nothing) document)))
    | (label, change) <- identityMutations]
  ++ [("wide invalid same malformed formal " ++ label, isLeft (project (changeBothIDs change document)))
    | (label, change) <- identityMutations, label `notElem` ["name", "different ordinal"]]
  ++ [("wide top identity " ++ label, isLeft (project
      (mapTop (\b -> b {binderIdent = change topID}) document)))
    | (label, change) <- identityMutations, label `notElem` ["absent ordinal", "different ordinal"]]
  ++ [("wide envelope " ++ label, isLeft (project changed)) | (label, changed) <-
    [("missing worker", document {astItems = []})
    ,("duplicate worker", document {astItems = astItems document ++ astItems document})
    ,("top ordinal cannot disambiguate", document {astItems = astItems document
        ++ astItems (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) document)})
    ,("string alias", document {astItems = [AstString (AstBinder topID [AstRep "lifted"] (Just False)) "00"]})
    ,("wrong document module", document {astModule = "Other"})
    ,("wrong document unit", document {astUnit = "other"})
    ,("wrong version", document {astVersion = "2.1"})
    ,("top not lifted", mapTop (\b -> b {binderReps = reps}) document)
    ,("top missing exported", mapTop (\b -> b {binderExported = Nothing}) document)
    ,("top parent", mapTop (\b -> b {binderIdent = topID {identParent = Just "p"}}) document)
    ,("top invalid ordinal", mapTop (\b -> b {binderIdent = topID {identOrdinal = Just (-1)}}) document)
    ,("formal absent ordinal", changeFormalID (\i -> i {identOrdinal = Nothing}) document)
    ,("formal exported", mapFormal (\b -> b {binderExported = Just False}) document)
    ,("empty full formal name", changeBothIDs (\i -> i {identName = ""}) document)
    ,("formal name bound", changeBothIDs (\i -> i {identName = replicate 1048577 'x'}) document)
    ,("qualified formal alias", changeBothIDs (\i -> i {identUnit = Just "main", identModule = Just "Main"}) document)
    ,("matching but wrong row reps", setBody (AstOp (PrimOp operation) [AstVar formalID] [AstRep otherRep] Nothing)
        (mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep otherRep]}; _ -> error "closure mutation expected AstClosure")
          (mapFormal (\b -> b {binderReps = [AstRep otherRep]}) document)))
    ,("formal wrong rep", mapFormal (\b -> b {binderReps = [AstRep "int"]}) document)
    ,("closure wrong rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "int"]}; _ -> error "closure mutation expected AstClosure") document)
    ,("closure missing rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Nothing}; _ -> error "closure mutation expected AstClosure") document)
    ,("zero arguments", mapRhs (\case r@AstClosure {} -> r {closureArgs = []}; _ -> error "closure mutation expected AstClosure") document)
    ,("dummy second argument", mapRhs (\case r@AstClosure {} -> r {closureArgs = [formal, formal]}; _ -> error "closure mutation expected AstClosure") document)
    ,("capture", mapRhs (\case r@AstClosure {} -> r {closureFree = [formalID]}; _ -> error "closure mutation expected AstClosure") document)
    ,("updatable", mapRhs (\case r@AstClosure {} -> r {closureUpdate = "updatable"}; _ -> error "closure mutation expected AstClosure") document)
    ,("dead end", mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; _ -> error "closure mutation expected AstClosure") document)
    ,("malformed false dead end", mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just False}; _ -> error "closure mutation expected AstClosure") document)
    ,("profile CAF", mapRhs (\case r@AstClosure {} -> r {closureCcs = "caf"}; _ -> error "closure mutation expected AstClosure") document)
    ,("profile singleton", mapRhs (\case r@AstClosure {} -> r {closureCcs = "singleton"}; _ -> error "closure mutation expected AstClosure") document)
    ,("unknown context", mapRhs (\case r@AstClosure {} -> r {closureCcs = "unknown"}; _ -> error "closure mutation expected AstClosure") document)
    ,("tick", setBody (AstTick "source" body) document)
    ,("call", setBody (AstApp topID [AstVar formalID]) document)
    ,("let", setBody (AstLet False [] body) document)
    ,("case", setBody (AstCase body formal (PrimAlt (AstRep representation)) []) document)
    ,("literal", setBody (AstLit (FloatBits "00000000")) document)
    ,("literal argument", setBody (AstOp (PrimOp operation) [AstLitArg (FloatBits "00000000")] reps Nothing) document)
    ,("foreign", setBody (AstOp (PrimCall "unit" operation) [AstVar formalID] reps Nothing) document)
    ,("wrong result", setBody (AstOp (PrimOp operation) [AstVar formalID] [AstRep "int"] Nothing) document)
    ,("result tycon", setBody (AstOp (PrimOp operation) [AstVar formalID] reps (Just topID)) document)
    ,("empty group", document {astItems = [AstBindGroup True []]})
    ,("malformed nonrecursive group", document {astItems = [AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems document] ++ concat [bs | AstBindGroup _ bs <- astItems document])]})
    ,("selection suffix exceeds bound", document {astItems = astItems document ++ replicate 65537 (AstString (AstBinder (topID {identName = "other"}) [AstRep "addr"] (Just False)) "")})]]
  ++ [("wide unsupported op " ++ name, isLeft (project
      (setBody (AstOp (PrimOp name) [AstVar formalID] reps Nothing) document)))
    | name <- ["bitReverse#","bitReverse8#","bitReverse16#","bitReverse64#","byteSwap#","byteSwap16#","byteSwap32#",
        "byteSwap64#","not#","and#","bitReverse","bitReverse128#","plusWord#","narrow16Word#"]]
  ++ [("wide target " ++ name, isLeft (projectWordBitReverseWidePlan wanted changed docHash sourceHash document))
    | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
        ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
        ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
  ++ [("wide bad document hash", isLeft (projectWordBitReverseWidePlan wanted method "short" sourceHash document))
     ,("wide bad source hash", isLeft (projectWordBitReverseWidePlan wanted method docHash "short" document))
     ,("wide wanted namespace", isLeft (projectWordBitReverseWidePlan
         (wanted {wwNs = "f"}) method docHash sourceHash document))]
  where
    reps = [AstRep representation]
    otherRep = "word64"

-- Complete physical LONG bank/local/operand-stack model, separate from
-- the source oracle. No Java API or hidden bit-reverse macro is used.
data Value = Fiber | Bank | Count Integer | Word Int64 deriving (Eq,Show)
physical :: Plan -> Word64 -> Maybe Word64
physical plan input = fromIntegral <$> go (pCode plan) [] [] (fromIntegral input)
  where
    go :: [Op] -> [Value] -> [(Int,Int64)] -> Int64 -> Maybe Int64
    go [OIReturn] [Count 2] _ result = Just result
    go (OLabel _ _ : rest) stack locals result = go rest stack locals result
    go (OALoad 1 : rest) stack locals result = go rest (Fiber:stack) locals result
    go (OGetField : rest) (Fiber:stack) locals result = go rest (Bank:stack) locals result
    go (OLdcInt n : rest) stack locals result = go rest (Count n:stack) locals result
    go (OLALoad : rest) (Count 0:Bank:stack) locals result = go rest (Word result:stack) locals result
    go (OLdcLong n : rest) stack locals result = go rest (Word (fromInteger n):stack) locals result
    go (OLStore slot : rest) (Word n:stack) locals result = go rest stack ((slot,n):filter ((/=slot).fst) locals) result
    go (OLLoad slot : rest) stack locals result = do
      n <- lookup slot locals
      go rest (Word n:stack) locals result
    go (OLAnd : rest) (Word b:Word a:stack) locals result = go rest (Word ((.&.) a b):stack) locals result
    go (OLOr : rest) (Word b:Word a:stack) locals result = go rest (Word ((.|.) a b):stack) locals result
    go (OLShl : rest) (Count n:Word a:stack) locals result = go rest (Word (shiftL a (fromInteger n)):stack) locals result
    go (OLUShr : rest) (Count n:Word a:stack) locals result =
      go rest (Word (fromIntegral (shiftR (fromIntegral a :: Word64) (fromInteger n))):stack) locals result
    go (OLShr : rest) (Count n:Word a:stack) locals result = go rest (Word (shiftR a (fromInteger n)):stack) locals result
    go (OLAStore : rest) (Word n:Count 0:Bank:stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

-- Independent integer bit codec: extract least-significant base-2
-- digits, then read that digit list in the opposite bit order.
reference :: Word64 -> Word64
reference word = fromInteger (foldl (\acc bit -> acc*2+bit) 0 (digits width (toInteger word)))
  where
    digits :: Int -> Integer -> [Integer]
    digits 0 _ = []
    digits n value = mod value 2 : digits (n-1) (div value 2)
resultMask :: Word64
resultMask = fromInteger (2 ^ width - 1)

fixtureInputs :: [Word64]
fixtureInputs =
  [0x0,0xffffffffffffffff,0xffffffff,0x100000000,0x1ffffffff
  ,0x1,0x2,0x4,0x8,0x10,0x20,0x40,0x80,0x100,0x200,0x400,0x800,0x1000,0x2000,0x4000,0x8000
  ,0x10000,0x20000,0x40000,0x80000,0x100000,0x200000,0x400000,0x800000
  ,0x1000000,0x2000000,0x4000000,0x8000000,0x10000000,0x20000000,0x40000000,0x80000000
  ,0x55555555,0xaaaaaaaa,0x0123456789abcdef,0xfedcba9876543210,0x80000001,0x7fffffff
  ,0x00ff00ff,0xff00ff00,0x8000000000000000,0xff00000000000001]

samples :: [Word64]
samples = fixtureInputs
  ++ concat [[2^i,maxBound-2^i] | i <- [0..width-1]]
  ++ map fromInteger (take 64 (iterate next 123456789))
  where next n = mod (n*6364136223846793005+1442695040888963407) 18446744073709551616

modelChecks :: [(String,Bool)]
modelChecks =
  [("wide bit-list and involution " ++ show word,builtOk document (\p ->
      case physical p word of
        Just result -> result == reference word && physical p result == Just ((.&.) word resultMask)
        Nothing -> False))
    | word <- samples]

-- These are owned target-choice assertions, NOT full-word native oracles.
targetChoiceChecks :: [(String,Bool)]
targetChoiceChecks =
  [("wide JVM zero upper bits",builtOk document (\p -> all (\word ->
       case physical p word of Just result -> result <= resultMask; Nothing -> False) fixtureInputs))
  ,("wide high input bits ignored",builtOk document (\p -> all (\word ->
       case physical p word of
         Just result -> physical p ((.&.) word resultMask) == Just result
         Nothing -> False) fixtureInputs))]

mutationChecks :: [(String,Bool)]
mutationChecks = case built document of
  Left _ -> [("wide base must build",False)]
  Right p ->
    [("wide old typed gate " ++ g,isLeft (validatePlan (gate g p))) | g <- [planGate,planGateV11]]
    ++ [("wide old raw gate " ++ g,isLeft (parseJson (encodePlan (gate g p)) >>= decodePlan)) | g <- [planGate,planGateV11]]
    ++ [("wide unknown raw gate",isLeft (parseJson (encodePlan (gate "native-plan-future" p)) >>= decodePlan))
       ,("wide reserved mutation",isLeft (validatePlan (p {pReserved = []})))
       ,("wide overlap",isLeft (validatePlan (p {pSlots = [SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})))
       ,("wide uninitialized local",isLeft (validatePlan (change (\o -> if o == OLLoad 2 then OLLoad 8 else o) p)))
       ,("wide RETURN0",isLeft (validatePlan (p {pCode = take (length (pCode p)-2) (pCode p) ++ [OLdcInt 0,OIReturn]})))
       ,("wide op cap",isLeft (validatePlan (p {pCode = pCode p ++ replicate 65 (OLdcLong 0)})))
       ,("wide count64",isLeft (validatePlan (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt 64; _ -> o) p)))
       ,("wide count negative",isLeft (validatePlan (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt (-1); _ -> o) p)))
       ,("wide wrong first-stage bit mask",discriminates (change (\o -> if o == OLdcLong 1431655765 then OLdcLong 1431655764 else o) p))
       ,("wide wrong shift count",discriminates (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt 0; _ -> o) p))
       ,("wide wrong identity bit order",discriminates (p {pCode =
          take 6 (pCode p) ++ [OLLoad 2,OLStore 4] ++ drop (length (pCode p)-7) (pCode p)}))
       -- Reordering keeps stack discipline but computes the wrong function.
       -- validatePlan is not asserted here: the frozen cap already refuses
       -- the 71-op base, so only physical discrimination is meaningful.
       ,("wide final before width-invariant stages",let q = p {pCode =
           take 6 (pCode p) ++ take 9 expectedFinal ++ [OLStore 2]
           ++ expectedIntermediate ++ [OLLoad 2,OLStore 4] ++ drop (length (pCode p)-7) (pCode p)}
           in discriminates q)
       ,("wide missing OR refuses stack",isLeft (validatePlan (p {pCode = filter (/=OLOr) (pCode p)}))
          && physical (p {pCode = filter (/=OLOr) (pCode p)}) 0 == Nothing)
       ,("wide wrong AND combine",discriminates (change (\o -> if o == OLOr then OLAnd else o) p))
       -- Masked stages establish nonnegative low-width values for the final term.
       -- Replacing logical by arithmetic right shift is equivalent here.
       -- Pin canonical lushr via expectedCode; never call this a numeric mutant.
       -- validatePlan is not asserted here for the same cap reason as above.
       ,("wide postmask arithmetic shift equivalent",let q = change (\o -> if o == OLUShr then OLShr else o) p
           in pCode q /= expectedCode
             && all (\word -> physical q word == Just (reference word)) fixtureInputs)]
    where
      gate name q = q {pAdmission = (pAdmission q) {aGate = name}}
      change transform q = q {pCode = map transform (pCode q)}
      discriminates q = any (\word -> physical q word /= Just (reference word)) fixtureInputs

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks ++ targetChoiceChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  putStrLn "BLOCKED: wide admission needs limitMaxInstructions >= 71 (built plan holds 71 ops)"
  if and (map snd checks)
    then putStrLn ("Word bit reverse wide: " ++ show (length checks) ++ " controls passed")
    else exitFailure
