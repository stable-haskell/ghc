-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic source and whole LONG-plan checks, not capture oracles.
-- Strict pinned GHC needs base and family/model/AST/reader/lowerer/encoder.
-- Independent bit-list and full LONG-stack models; EVERY count result bit
-- is defined, including narrow rows. Original observers print the FULL Word.
-- All Haskell execution and original native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import WordClz8 (projectWordClz8Plan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Lane = P8 deriving (Eq,Show)
lanes :: [Lane]
lanes = [P8]
representation :: Lane -> String
representation _ = "word"
operation :: Lane -> String
operation _ = "clz8#"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz8" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawClz8" Nothing Nothing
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
project = projectWordClz8Plan wanted method docHash sourceHash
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

-- Separate literal expected wire, never the producer's private builder.
expectedCode :: Lane -> [Op]
expectedCode _ =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLdcLong 255,OLAnd,OLStore 2]
  ++ [OLLoad 2,OLLoad 2,OLdcInt 1,OLUShr,OLOr,OLStore 2]
  ++ [OLLoad 2,OLLoad 2,OLdcInt 2,OLUShr,OLOr,OLStore 2]
  ++ [OLLoad 2,OLLoad 2,OLdcInt 4,OLUShr,OLOr,OLStore 2]
  ++ [OLLoad 2,OLLoad 2,OLdcInt 1,OLUShr,OLdcLong 85,OLAnd,OLSub,OLStore 2]
  ++ [OLLoad 2,OLdcLong 51,OLAnd,OLLoad 2,OLdcInt 2,OLUShr,OLdcLong 51,OLAnd,OLAdd,OLStore 2]
  ++ [OLdcLong 8,OLLoad 2,OLdcInt 4,OLUShr,OLLoad 2,OLAdd,OLdcLong 15,OLAnd,OLSub,OLStore 4]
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
        OLAnd -> Just (-2); OLOr -> Just (-2); OLSub -> Just (-2); OLAdd -> Just (-2)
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
          && length (pCode p) == 61 && peakWords (pCode p) == Just 6))
      ,(show lane ++ " provenance and actual target", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawClz8" "v"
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
          (mapRhs (\r -> case r of
              c@AstClosure {} -> c {closureCcs = "current"}
              AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc) roundTrip)
      ,(show lane ++ " maximum canonical method", case projectWordClz8Plan wanted
          (method {msName = "b2147483647"}) docHash sourceHash doc of
          Right plan -> roundTrip plan; Left _ -> False)
      ,(show lane ++ " uppercase hash contract", case projectWordClz8Plan wanted method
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
            (mapRhs (\r -> case r of
                c@AstClosure {} -> c {closureTypeReps = Just [AstRep otherRep]}
                AstConRhs {} -> error "clz8 fixture expected a closure RHS")
              (mapFormal (\b -> b {binderReps = [AstRep otherRep]}) doc)))
        ,("wrong operation-derived input", mapFormal (\b -> b {binderReps = [AstRep otherRep]}) doc)
        ,("word64 result forbidden", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep "word64"] Nothing)
            (mapRhs (\r -> case r of
                c@AstClosure {} -> c {closureTypeReps = Just [AstRep "word64"]}
                AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc))
        ,("formal wrong rep", mapFormal (\b -> b {binderReps = [AstRep "int"]}) doc)
        ,("closure wrong rep", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureTypeReps = Just [AstRep "int"]}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("closure missing rep", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureTypeReps = Nothing}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("zero arguments", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureArgs = []}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("dummy second argument", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureArgs = [formal lane, formal lane]}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("capture", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureFree = [formalID]}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("updatable", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureUpdate = "updatable"}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("dead end", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureDeadEnd = Just True}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("malformed false dead end", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureDeadEnd = Just False}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("profile CAF", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureCcs = "caf"}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("profile singleton", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureCcs = "singleton"}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
        ,("unknown context", mapRhs (\r -> case r of
            c@AstClosure {} -> c {closureCcs = "unknown"}
            AstConRhs {} -> error "clz8 fixture expected a closure RHS") doc)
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
        | name <- ["clz16#","clz32#","clz64#","clz#","clz","clz128#","ctz8#","ctz#",
            "popCnt8#","popCnt#","bitReverse8#","byteSwap16#","not#","narrow8Word#"]]
      ++ [(show lane ++ " target " ++ name, isLeft (projectWordClz8Plan wanted changed docHash sourceHash doc))
        | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
            ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
            ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
      ++ [(show lane ++ " bad document hash", isLeft (projectWordClz8Plan wanted method "short" sourceHash doc))
         ,(show lane ++ " bad source hash", isLeft (projectWordClz8Plan wanted method docHash "short" doc))
         ,(show lane ++ " wanted namespace", isLeft (projectWordClz8Plan
             (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where
        doc = document lane
        reps = [AstRep "word"]
        otherRep = if representation lane == "word" then "word64" else "word"

-- Complete physical LONG bank/local/operand-stack model, separate from
-- the source oracle. No Java API or hidden leading-zero macro is used.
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
    go (OLSub : rest) (Word b:Word a:stack) locals result = go rest (Word (a-b):stack) locals result
    go (OLAdd : rest) (Word b:Word a:stack) locals result = go rest (Word (a+b):stack) locals result
    go (OLUShr : rest) (Count n:Word a:stack) locals result =
      go rest (Word (fromIntegral (shiftR (fromIntegral a :: Word64) (fromInteger n))):stack) locals result
    go (OLShr : rest) (Count n:Word a:stack) locals result = go rest (Word (shiftR a (fromInteger n)):stack) locals result
    go (OLAStore : rest) (Word n:Count 0:Bank:stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

-- Independent ORIGINAL low8 bits scanned MOST significant first.
-- No spread, subtraction or population-count identity appears here.
reference :: Lane -> Word64 -> Word64
reference _ word = fromIntegral (scan 0 (reverse (bits 8 (toInteger word))))
  where
    bits :: Int -> Integer -> [Integer]
    bits 0 _ = []
    bits n value = mod value 2 : bits (n-1) (div value 2)
    scan :: Int -> [Integer] -> Int
    scan n [] = n
    scan n (0:rest) = scan (n+1) rest
    scan n _ = n

fixtureInputs :: [Word64]
fixtureInputs = [0x0,0xffffffffffffffff,0x1,0x2,0x4,0x8,0x10,0x20,0x40,0x80,0xff,0x100,0xffff,0x10000,0x80000000,0xffffffff,0x100000000,0x8000000000000000,0x5555555555555555,0xaaaaaaaaaaaaaaaa,0x123456789abcdef,0xfedcba9876543210,0x8000000000000080,0x8000000000000001]

samples :: Lane -> [Word64]
samples _ = fixtureInputs ++ [0..255] ++ [shiftL byte 8 | byte <- [0..255]]
  ++ concat [[shiftL 1 bit,maxBound-shiftL 1 bit] | bit <- [0..63 :: Int]]
  ++ map fromInteger (take 64 (iterate next 123456789))
  where
    next :: Integer -> Integer
    next n = mod (n*6364136223846793005+1442695040888963407) 18446744073709551616

modelChecks :: [(String,Bool)]
modelChecks =
  [(show lane ++ " full-output bit-list " ++ show word,accepted (document lane) (\p ->
      physical p word == Just (reference lane word)))
    | lane <- lanes,word <- samples lane]

resultChecks :: [(String,Bool)]
resultChecks =
  [("full defined result0..8",accepted (document P8) (\p -> all (\x ->
      case physical p x of Just n -> n <= 8; Nothing -> False) (samples P8)))
  ,("high input bits ignored",accepted (document P8) (\p -> all (\x ->
      physical p x == physical p ((.&.) x 255)) (samples P8)))
  ,("zero and high-only return8",accepted (document P8) (\p -> all (\x -> physical p x == Just 8)
      [0,256,65536,0x8000000000000000]))
  ,("all8 positions independently scanned",all (\i -> reference P8 (shiftL 1 i) == fromIntegral (7-i)) [0..7 :: Int])]

-- Total index replacement: an unexpectedly short canonical plan fails loudly.
replaceAt :: Int -> Op -> [Op] -> [Op]
replaceAt 0 op (_:rest) = op:rest
replaceAt n op (x:rest) | n > 0 = x:replaceAt (n-1) op rest
replaceAt _ _ _ = error "canonical clz8 plan index is absent"

mutationChecks :: [(String,Bool)]
mutationChecks = case project (document P8) of
  Left _ -> [("base must admit",False)]
  Right p ->
    [("old typed gate " ++ gateName,isLeft (validatePlan (gate gateName p))) | gateName <- [planGate,planGateV11]]
    ++ [("old raw gate " ++ gateName,isLeft (parseJson (encodePlan (gate gateName p)) >>= decodePlan)) | gateName <- [planGate,planGateV11]]
    ++ [("unknown raw gate",isLeft (parseJson (encodePlan (gate "native-plan-future" p)) >>= decodePlan))
       ,("reserved",isLeft (validatePlan (p {pReserved=[]})))
       ,("overlap",isLeft (validatePlan (p {pSlots=[SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})))
       ,("uninitialized",isLeft (validatePlan (edit 8 (OLLoad 8) p)))
       ,("RETURN0",isLeft (validatePlan (edit 59 (OLdcInt 0) p)))
       ,("op cap",isLeft (validatePlan (p {pCode=pCode p ++ replicate 65 (OLdcLong 0)})))
       ,("count64",isLeft (validatePlan (edit 46 (OLdcInt 64) p)))
       ,("count negative",isLeft (validatePlan (edit 46 (OLdcInt (-1)) p)))
       ,("missing input mask",discriminates (p {pCode=take 5 (pCode p) ++ drop 7 (pCode p)}))
       ,("wrong input mask",discriminates (edit 5 (OLdcLong 254) p))
       ,("spread1 distance",discriminates (edit 10 (OLdcInt 2) p))
       ,("spread2 distance",discriminates (edit 16 (OLdcInt 1) p))
       ,("spread4 distance",discriminates (edit 22 (OLdcInt 3) p))
       ,("spread AND",discriminates (edit 12 OLAnd p))
       ,("missing spread1",discriminates (p {pCode=take 8 (pCode p) ++ drop 14 (pCode p)}))
       ,("pair mask",discriminates (edit 30 (OLdcLong 84) p))
       ,("pair subtract",discriminates (edit 32 OLAdd p))
       ,("nibble mask",discriminates (edit 35 (OLdcLong 50) p))
       ,("final input8",discriminates (edit 44 (OLdcLong 7) p))
       ,("final mask",discriminates (edit 50 (OLdcLong 14) p))
       ,("final subtract reversed",let q=p {pCode=take 44 (pCode p)
            ++ [OLLoad 2,OLdcInt 4,OLUShr,OLLoad 2,OLAdd,OLdcLong 15,OLAnd,OLdcLong 8,OLSub,OLStore 4]
            ++ drop 54 (pCode p)} in discriminates q)
       ,("arithmetic right is equivalent",let q=p {pCode=map (\o -> if o==OLUShr then OLShr else o) (pCode p)}
          in pCode q /= expectedCode P8 && validatePlan q == Right ()
            && all (\x -> physical q x == Just (reference P8 x)) (samples P8))
       ,("final left-first is numeric equivalent but peaks7",let q=p {pCode=take 44 (pCode p)
            ++ [OLdcLong 8,OLLoad 2,OLLoad 2,OLdcInt 4,OLUShr,OLAdd,OLdcLong 15,OLAnd,OLSub,OLStore 4]
            ++ drop 54 (pCode p)} in peakWords (pCode q)==Just 7
              && all (\x -> physical q x == Just (reference P8 x)) (samples P8))]
  where
    gate name p=p {pAdmission=(pAdmission p) {aGate=name}}
    edit index op p=p {pCode=replaceAt index op (pCode p)}
    discriminates p=validatePlan p==Right () && any (\x -> physical p x /= Just (reference P8 x)) (samples P8)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks ++ resultChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("Word8 leading zeros: " ++ show (length checks) ++ " controls passed")
    else exitFailure
