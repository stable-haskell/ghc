-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic source and whole LONG-plan checks, not capture oracles.
-- Strict pinned GHC needs base and family/model/AST/reader/lowerer/encoder.
-- Independent bit-list and full LONG-stack models; EVERY count result bit
-- is defined, including narrow rows. Original observers print the FULL Word.
-- All Haskell execution and original native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Bits ((.&.), (.|.), xor, shiftL, shiftR)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import WordCtz (projectWordCtzPlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Lane = P8 | P16 | P32 | P64 | PWord deriving (Eq,Show)
lanes :: [Lane]
lanes = [P8,P16,P32,P64,PWord]
representation :: Lane -> String
representation P64 = "word64"
representation _ = "word"
operation :: Lane -> String
operation P8 = "ctz8#"
operation P16 = "ctz16#"
operation P32 = "ctz32#"
operation P64 = "ctz64#"
operation PWord = "ctz#"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawCtz" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawCtz" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: Lane -> AstBinder
formal lane = AstBinder formalID [AstRep (representation lane)] Nothing
body :: Lane -> AstExpr
body lane = AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep "word"] Nothing
document :: Lane -> AstDoc
document lane = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal lane] (body lane)
      (Just [AstRep "word"]) Nothing)]] [] [] []
project :: AstDoc -> Either String Plan
project = projectWordCtzPlan wanted method docHash sourceHash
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

width :: Lane -> Int
width P8 = 8
width P16 = 16
width P32 = 32
width P64 = 64
width PWord = 64

-- Separate literal expected wire, not the producer's private builder.
expectedCode :: Lane -> [Op]
expectedCode lane =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
  ++ [OLLoad 2,OLdcLong (-1),OLXor,OLLoad 2,OLdcLong 1,OLSub,OLAnd]
  ++ (if width lane < 64 then [OLdcLong (2 ^ width lane - 1),OLAnd] else []) ++ [OLStore 2]
  ++ [OLLoad 2,OLLoad 2,OLdcInt 1,OLUShr,OLdcLong 6148914691236517205,OLAnd,OLSub,OLStore 2]
  ++ [OLLoad 2,OLdcLong 3689348814741910323,OLAnd,OLLoad 2,OLdcInt 2,OLUShr,
      OLdcLong 3689348814741910323,OLAnd,OLAdd,OLStore 2]
  ++ [OLLoad 2,OLLoad 2,OLdcInt 4,OLUShr,OLAdd,OLdcLong 1085102592571150095,OLAnd,OLStore 2]
  ++ [OLLoad 2,OLdcLong 72340172838076673,OLMul,OLdcInt 56,OLUShr,OLStore 4]
  ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

peakWords :: [Op] -> Maybe Int
peakWords = go 0 0
  where
    go :: Int -> Int -> [Op] -> Maybe Int
    go depth peak [] = if depth == 0 then Just peak else Nothing
    go depth peak (op:rest) = do
      delta <- case op of
        OLabel _ _ -> Just 0; OALoad _ -> Just 1; OGetField -> Just 0
        OLdcInt _ -> Just 1; OLALoad -> Just 0; OLdcLong _ -> Just 2
        OLStore _ -> Just (-2); OLLoad _ -> Just 2
        OLAnd -> Just (-2); OLXor -> Just (-2); OLSub -> Just (-2); OLAdd -> Just (-2); OLMul -> Just (-2)
        OLUShr -> Just (-1); OLAStore -> Just (-4); OIReturn -> Just (-1)
        _ -> Nothing
      let next = depth + delta
      if next < 0 then Nothing else go next (max peak next) rest

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " exact serialized operations", accepted doc (\p -> pCode p == expectedCode lane))
      ,(show lane ++ " codec and layout", accepted doc (\p -> roundTrip p
          && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
          && length (pCode p) == (if width lane < 64 then 55 else 53) && peakWords (pCode p) == Just 6))
      ,(show lane ++ " provenance and actual target", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawCtz" "v"
          && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
          && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12))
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
      ,(show lane ++ " maximum canonical method", case projectWordCtzPlan wanted
          (method {msName = "b2147483647"}) docHash sourceHash doc of
          Right plan -> roundTrip plan; Left _ -> False)
      ,(show lane ++ " uppercase hash contract", case projectWordCtzPlan wanted method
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
        ,("empty full formal name", changeBothIDs (\i -> i {identName = ""}) doc)
        ,("formal name bound", changeBothIDs (\i -> i {identName = replicate 1048577 'x'}) doc)
        ,("qualified formal alias", changeBothIDs (\i -> i {identUnit = Just "main", identModule = Just "Main"}) doc)
        ,("matching but wrong row reps", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep otherRep] Nothing)
            (mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep otherRep]}; _ -> error "closure mutation expected AstClosure")
              (mapFormal (\b -> b {binderReps = [AstRep otherRep]}) doc)))
        ,("wrong operation-derived input", mapFormal (\b -> b {binderReps = [AstRep otherRep]}) doc)
        ,("word64 result forbidden", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep "word64"] Nothing)
            (mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word64"]}; _ -> error "closure mutation expected AstClosure") doc))
        ,("formal wrong rep", mapFormal (\b -> b {binderReps = [AstRep "int"]}) doc)
        ,("closure wrong rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "int"]}; _ -> error "closure mutation expected AstClosure") doc)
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
        ,("wrong result", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep "int"] Nothing) doc)
        ,("result tycon", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] reps (Just topID)) doc)
        ,("empty group", doc {astItems = [AstBindGroup True []]})
        ,("malformed nonrecursive group", doc {astItems = [AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems doc] ++ concat [bs | AstBindGroup _ bs <- astItems doc])]})
        ,("selection suffix exceeds bound", doc {astItems = astItems doc ++ replicate 65537 (AstString (AstBinder (topID {identName = "other"}) [AstRep "addr"] (Just False)) "")})]]
      ++ [(show lane ++ " unsupported op " ++ name, isLeft (project
          (setBody (AstOp (PrimOp name) [AstVar formalID] reps Nothing) doc)))
        | name <- ["bitReverse#","bitReverse32#","bitReverse64#","byteSwap#","byteSwap16#","byteSwap32#",
            "byteSwap64#","not#","and#","ctz","ctz128#","popCnt#","plusWord#","narrow16Word#"]]
      ++ [(show lane ++ " target " ++ name, isLeft (projectWordCtzPlan wanted changed docHash sourceHash doc))
        | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
            ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
            ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
      ++ [(show lane ++ " bad document hash", isLeft (projectWordCtzPlan wanted method "short" sourceHash doc))
         ,(show lane ++ " bad source hash", isLeft (projectWordCtzPlan wanted method docHash "short" doc))
         ,(show lane ++ " wanted namespace", isLeft (projectWordCtzPlan
             (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where
        doc = document lane
        reps = [AstRep "word"]
        otherRep = if representation lane == "word" then "word64" else "word"

-- Complete physical LONG bank/local/operand-stack model, separate from
-- the source oracle. No Java API or hidden population-count macro is used.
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
    go (OLXor : rest) (Word b:Word a:stack) locals result = go rest (Word (xor a b):stack) locals result
    go (OLOr : rest) (Word b:Word a:stack) locals result = go rest (Word ((.|.) a b):stack) locals result
    go (OLSub : rest) (Word b:Word a:stack) locals result = go rest (Word (a-b):stack) locals result
    go (OLAdd : rest) (Word b:Word a:stack) locals result = go rest (Word (a+b):stack) locals result
    go (OLMul : rest) (Word b:Word a:stack) locals result = go rest (Word (a*b):stack) locals result
    go (OLUShr : rest) (Count n:Word a:stack) locals result =
      go rest (Word (fromIntegral (shiftR (fromIntegral a :: Word64) (fromInteger n))):stack) locals result
    go (OLShr : rest) (Count n:Word a:stack) locals result = go rest (Word (shiftR a (fromInteger n)):stack) locals result
    go (OLAStore : rest) (Word n:Count 0:Bank:stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

-- Independent ORIGINAL-input low-to-high bit-list scan. No complement,
-- subtraction, population count or SWAR identity appears in this oracle.
reference :: Lane -> Word64 -> Word64
reference lane word = fromIntegral (scan 0 (bits (width lane) (toInteger word)))
  where
    bits :: Int -> Integer -> [Integer]
    bits 0 _ = []
    bits n value = mod value 2 : bits (n-1) (div value 2)
    scan :: Int -> [Integer] -> Int
    scan n [] = n
    scan n (0:rest) = scan (n+1) rest
    scan n _ = n
inputMask :: Lane -> Word64
inputMask lane = fromInteger (2 ^ width lane - 1)

fixtureInputs :: [Word64]
fixtureInputs =
  [0,0xffffffffffffffff,1,0x8000000000000000,0x80,0xff,0x100,0x8000,0xffff,0x10000,
   0x80000000,0xffffffff,0x100000000,0x7fffffffffffffff,0x5555555555555555,0xaaaaaaaaaaaaaaaa,
   0x0123456789abcdef,0xfedcba9876543210,0x0000000100000001,0x8080808080808080,
   0x0101010101010101,0x0f0f0f0f0f0f0f0f,0xf0f0f0f0f0f0f0f0,0x8000000000000001]

samples :: Lane -> [Word64]
samples lane = fixtureInputs
  ++ concat [[shiftL 1 bit,maxBound-shiftL 1 bit] | bit <- [0..63 :: Int]]
  ++ lowInputs lane ++ map fromInteger (take 64 (iterate next 123456789))
  where
    next :: Integer -> Integer
    next n = mod (n*6364136223846793005+1442695040888963407) 18446744073709551616
    lowInputs :: Lane -> [Word64]
    lowInputs P8 = [0..255]
    lowInputs P16 = [0..255] ++ [shiftL byte 8 | byte <- [0..255]]
    lowInputs _ = []

modelChecks :: [(String,Bool)]
modelChecks =
  [(show lane ++ " full-output bit-list " ++ show word,accepted (document lane) (\p ->
      physical p word == Just (reference lane word)))
    | lane <- lanes,word <- samples lane]

resultChecks :: [(String,Bool)]
resultChecks = concat
  [[(show lane ++ " all defined result bits/count bound",accepted (document lane) (\p -> all (\word ->
       case physical p word of Just result -> result <= fromIntegral (width lane); Nothing -> False) fixtureInputs))
    ,(show lane ++ " high input bits ignored",accepted (document lane) (\p -> all (\word ->
       physical p word == physical p ((.&.) word (inputMask lane))) fixtureInputs))
    ,(show lane ++ " zero LOW-N returns N",accepted (document lane) (\p ->
       physical p 0 == Just (fromIntegral (width lane))
       && physical p (fromInteger (2 ^ width lane)) == Just (fromIntegral (width lane))))]
    | lane <- lanes]

-- A deliberately WRONG unbounded multiplication model: it omits the JVM
-- modulo2^64 operation. Counts from widths16/32/64 can set bits above63 in
-- this product; do not replace the real Int64 multiplication by Integer.
unwrappedProduct :: Lane -> Word64 -> Integer
unwrappedProduct lane word = div (stage3 * 72340172838076673) (2 ^ (56 :: Int))
  where
    original = toInteger word
    transformed = (.&.) (18446744073709551615-original) (mod (original-1) 18446744073709551616)
    x = (.&.) transformed (toInteger (inputMask lane))
    stage1 = x - (.&.) (div x 2) 6148914691236517205
    stage2 = (.&.) stage1 3689348814741910323
      + (.&.) (div stage1 4) 3689348814741910323
    stage3 = (.&.) (stage2 + div stage2 16) 1085102592571150095

mutationChecks :: [(String,Bool)]
mutationChecks = concatMap checks lanes
  where
    checks lane = case project (document lane) of
      Left _ -> [(show lane ++ " base must admit",False)]
      Right p ->
        [(show lane ++ " old typed gate " ++ g,isLeft (validatePlan (gate g p))) | g <- [planGate,planGateV11]]
        ++ [(show lane ++ " old raw gate " ++ g,isLeft (parseJson (encodePlan (gate g p)) >>= decodePlan)) | g <- [planGate,planGateV11]]
        ++ [(show lane ++ " unknown raw gate",isLeft (parseJson (encodePlan (gate "native-plan-future" p)) >>= decodePlan))
           ,(show lane ++ " reserved mutation",isLeft (validatePlan (p {pReserved = []})))
           ,(show lane ++ " overlap",isLeft (validatePlan (p {pSlots = [SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})))
           ,(show lane ++ " uninitialized local",isLeft (validatePlan (change (\o -> if o == OLLoad 2 then OLLoad 8 else o) p)))
           ,(show lane ++ " RETURN0",isLeft (validatePlan (p {pCode = take (length (pCode p)-2) (pCode p) ++ [OLdcInt 0,OIReturn]})))
           ,(show lane ++ " op cap",isLeft (validatePlan (p {pCode = pCode p ++ replicate 65 (OLdcLong 0)})))
           ,(show lane ++ " count64",isLeft (validatePlan (change (\o -> if o == OLdcInt 56 then OLdcInt 64 else o) p)))
           ,(show lane ++ " negative count",isLeft (validatePlan (change (\o -> if o == OLdcInt 56 then OLdcInt (-1) else o) p)))
           ,(show lane ++ " missing complement",discriminates lane (p {pCode = take 7 (pCode p) ++ drop 9 (pCode p)}))
           ,(show lane ++ " transform x+1 instead of x-1",discriminates lane (p {pCode =
                take 11 (pCode p) ++ [OLAdd] ++ drop 12 (pCode p)}))
           ,(show lane ++ " transform OR instead of AND",discriminates lane (p {pCode =
                take 12 (pCode p) ++ [OLOr] ++ drop 13 (pCode p)}))
           ,(show lane ++ " reversed transform subtraction",discriminates lane (p {pCode =
                take 6 (pCode p) ++ [OLLoad 2,OLdcLong (-1),OLXor,OLdcLong 1,OLLoad 2,OLSub,OLAnd]
                ++ drop 13 (pCode p)}))
           ,(show lane ++ " wrong first-stage mask",discriminates lane (change (\o ->
                if o == OLdcLong 6148914691236517205 then OLdcLong 6148914691236517204 else o) p))
           ,(show lane ++ " missing first-stage mask",discriminates lane (p {pCode = stripMask 6148914691236517205 (pCode p)}))
           ,(show lane ++ " wrong first shift",discriminates lane (change (\o -> if o == OLdcInt 1 then OLdcInt 2 else o) p))
           ,(show lane ++ " wrong subtract operation",discriminates lane (change (\o -> if o == OLSub then OLAdd else o) p))
           ,(show lane ++ " wrong nibble mask",discriminates lane (change (\o ->
                if o == OLdcLong 1085102592571150095 then OLdcLong 1085102592571150094 else o) p))
           -- H-1 changes only a low multiplier byte and is NOT a reliable
           -- narrow-input discriminator. Mutate the HIGH byte coefficient.
           ,(show lane ++ " wrong multiplier high byte",discriminates lane (change (\o ->
                if o == OLdcLong 72340172838076673 then OLdcLong 282578800148737 else o) p))
           ,(show lane ++ " wrong final shift",discriminates lane (change (\o -> if o == OLdcInt 56 then OLdcInt 55 else o) p))
           ,(show lane ++ " missing multiply refuses stack",isLeft (validatePlan (p {pCode = filter (/=OLMul) (pCode p)}))
                && physical (p {pCode = filter (/=OLMul) (pCode p)}) 0 == Nothing)
           -- One input byte cannot overflow this product; omission of the
           -- wrap is discriminating only for the wider rows.
           ,(show lane ++ (if width lane == 8 then " byte product fits64" else " modulo multiplication required"),
                if width lane == 8 then unwrappedProduct lane 0 == toInteger (reference lane 0)
                else unwrappedProduct lane 0 /= toInteger (reference lane 0))
           -- Exact wire pins lushr, but arithmetic right yields the same
           -- observed count under these masks/invariants; not a bad oracle.
           ,(show lane ++ " arithmetic right is equivalent",let q = change (\o -> if o == OLUShr then OLShr else o) p
               in pCode q /= expectedCode lane && validatePlan q == Right ()
                  && all (\word -> physical q word == Just (reference lane word)) fixtureInputs)]
        ++ [(show lane ++ " missing post-transform mask",discriminates lane (p {pCode = stripMask (2 ^ width lane-1) (pCode p)}))
            | width lane < 64]
        ++ [(show lane ++ " only pre-mask is wrong at low zero",let q = p {pCode =
                take 5 (pCode p) ++ [OLdcLong (2 ^ width lane-1),OLAnd,OLStore 2]
                ++ take 7 (drop 6 (pCode p)) ++ [OLStore 2] ++ drop 16 (pCode p)}
              in validatePlan q == Right () && physical q 0 == Just 64
                 && physical p 0 == Just (fromIntegral (width lane))) | width lane < 64]
    gate name p = p {pAdmission = (pAdmission p) {aGate = name}}
    change transform p = p {pCode = map transform (pCode p)}
    discriminates lane p = validatePlan p == Right ()
      && any (\word -> physical p word /= Just (reference lane word)) fixtureInputs
    stripMask :: Integer -> [Op] -> [Op]
    stripMask mask (OLdcLong n:OLAnd:rest) | n == mask = rest
    stripMask mask (op:rest) = op : stripMask mask rest
    stripMask _ [] = []

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks ++ resultChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("Word trailing zeros: " ++ show (length checks) ++ " controls passed")
    else exitFailure
