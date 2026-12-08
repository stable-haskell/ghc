-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic source and whole LONG-plan checks, not capture oracles.
-- Strict pinned GHC needs base and family/model/AST/reader/lowerer/encoder.
-- Narrow owned models assert the JVM zero-upper-bit choice. Their NEW native
-- fixture observers compare only defined low bits; no native upper-bit claim.
-- All Haskell execution and original native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import WordByteSwap (projectWordByteSwapPlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Lane = WordLane | Word64Lane | Word16Lane | Word32Lane deriving (Eq, Show)

lanes :: [Lane]
lanes = [WordLane, Word64Lane, Word16Lane, Word32Lane]
representation :: Lane -> String
representation WordLane = "word"
representation Word64Lane = "word64"
representation Word16Lane = "word"
representation Word32Lane = "word"
operation :: Lane -> String
operation WordLane = "byteSwap#"
operation Word64Lane = "byteSwap64#"
operation Word16Lane = "byteSwap16#"
operation Word32Lane = "byteSwap32#"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawSwap" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawSwap" Nothing Nothing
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
project = projectWordByteSwapPlan wanted method docHash sourceHash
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
width Word16Lane = 16
width Word32Lane = 32
width _ = 64

-- Fixed independent canonical op vectors. Numeric expectations below use
-- base-256 digit reversal, not these masks/shifts or the producer helper.
expectedTerms :: Int -> [[Op]]
expectedTerms 16 =
  [[OLLoad 2,OLdcLong 255,OLAnd,OLdcInt 8,OLShl]
  ,[OLLoad 2,OLdcInt 8,OLUShr,OLdcLong 255,OLAnd]]
expectedTerms 32 =
  [[OLLoad 2,OLdcLong 255,OLAnd,OLdcInt 24,OLShl]
  ,[OLLoad 2,OLdcLong 65280,OLAnd,OLdcInt 8,OLShl]
  ,[OLLoad 2,OLdcInt 8,OLUShr,OLdcLong 65280,OLAnd]
  ,[OLLoad 2,OLdcInt 24,OLUShr,OLdcLong 255,OLAnd]]
expectedTerms 64 =
  [[OLLoad 2,OLdcLong 255,OLAnd,OLdcInt 56,OLShl]
  ,[OLLoad 2,OLdcLong 65280,OLAnd,OLdcInt 40,OLShl]
  ,[OLLoad 2,OLdcLong 16711680,OLAnd,OLdcInt 24,OLShl]
  ,[OLLoad 2,OLdcLong 4278190080,OLAnd,OLdcInt 8,OLShl]
  ,[OLLoad 2,OLdcInt 8,OLUShr,OLdcLong 4278190080,OLAnd]
  ,[OLLoad 2,OLdcInt 24,OLUShr,OLdcLong 16711680,OLAnd]
  ,[OLLoad 2,OLdcInt 40,OLUShr,OLdcLong 65280,OLAnd]
  ,[OLLoad 2,OLdcInt 56,OLUShr,OLdcLong 255,OLAnd]]
expectedTerms _ = []

expectedCode :: Lane -> [Op]
expectedCode lane =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
  ++ concat (zipWith (\i ops -> ops ++ (if i == (0 :: Int) then [] else [OLOr])) [0..] (expectedTerms (width lane)))
  ++ [OLStore 4,OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " exact serialized operations", accepted doc (\p -> pCode p == expectedCode lane))
      ,(show lane ++ " codec and layout", accepted doc (\p -> roundTrip p
          && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
          && length (pCode p) == (div (6 * width lane) 8 + 13)))
      ,(show lane ++ " provenance and actual target", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawSwap" "v"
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
      ,(show lane ++ " maximum canonical method", case projectWordByteSwapPlan wanted
          (method {msName = "b2147483647"}) docHash sourceHash doc of
          Right plan -> roundTrip plan; Left _ -> False)
      ,(show lane ++ " uppercase hash contract", case projectWordByteSwapPlan wanted method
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
        | name <- ["not#","not64#","and#","or#","xor#","narrow16Word#","narrow32Word#",
            "bitReverse#","byteSwap8#","byteSwap128#","plusWord#","byteSwap",
            if lane == Word64Lane then "byteSwap#" else "byteSwap64#"]]
      ++ [(show lane ++ " target " ++ name, isLeft (projectWordByteSwapPlan wanted changed docHash sourceHash doc))
        | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
            ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
            ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
      ++ [(show lane ++ " bad document hash", isLeft (projectWordByteSwapPlan wanted method "short" sourceHash doc))
         ,(show lane ++ " bad source hash", isLeft (projectWordByteSwapPlan wanted method docHash "short" doc))
         ,(show lane ++ " wanted namespace", isLeft (projectWordByteSwapPlan
             (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where
        doc = document lane
        reps = [AstRep (representation lane)]
        otherRep = if representation lane == "word" then "word64" else "word"

-- Complete physical LONG bank/local/operand-stack model, separate from
-- the source oracle. No Java API or hidden byte-reverse macro is used.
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

-- Independent integer byte codec: extract least-significant base-256
-- digits, then read that digit list in the opposite byte order.
reference :: Lane -> Word64 -> Word64
reference lane word = fromInteger (go 0 (digits (div (width lane) 8) (toInteger word)))
  where
    -- Total: explicit strict recursion over the base-256 digits (no lazy 'foldl').
    go :: Integer -> [Integer] -> Integer
    go acc [] = acc
    go acc (byte : rest) =
      let acc' = acc * 256 + byte
      in acc' `seq` go acc' rest
    digits :: Int -> Integer -> [Integer]
    digits 0 _ = []
    digits n value = mod value 256 : digits (n-1) (div value 256)
resultMask :: Lane -> Word64
resultMask lane = fromInteger (2 ^ width lane - 1)

fixtureInputs :: [Word64]
fixtureInputs = [0x0,0xffffffffffffffff,0x1,0x8000000000000000,0xff,0xff00,0xff0000,0xff000000,0xff00000000,0xff0000000000,0xff000000000000,0xff00000000000000,0x0123456789abcdef,0xfedcba9876543210,0xefcdab8967452301,0x80,0xffff,0x10000,0xffffffff,0x100000000,0xaaaaaaaaaaaaaaaa,0x5555555555555555,0x8070605040302010,0x1020304050607080]
samples :: Lane -> [Word64]
samples lane = fixtureInputs
  ++ [fromInteger (byte * 256 ^ i) | i <- [0 .. div (width lane) 8 - 1],byte <- [0..255]]
  ++ map fromInteger (take 64 (iterate next 123456789))
  where next n = mod (n*6364136223846793005+1442695040888963407) 18446744073709551616

modelChecks :: [(String,Bool)]
modelChecks =
  [(show lane ++ " byte-codec and involution " ++ show word,accepted (document lane) (\p ->
      case physical p word of
        Just result -> result == reference lane word && physical p result == Just ((.&.) word (resultMask lane))
        Nothing -> False))
    | lane <- lanes,word <- samples lane]

-- These are owned target-choice assertions, NOT full-word native oracles.
targetChoiceChecks :: [(String,Bool)]
targetChoiceChecks = concat
  [[(show lane ++ " JVM zero upper bits",accepted (document lane) (\p -> all (\word ->
       case physical p word of Just result -> result <= resultMask lane; Nothing -> False) fixtureInputs))
    ,(show lane ++ " high input bytes ignored",accepted (document lane) (\p -> all (\word ->
       case physical p word of
         Just result -> physical p ((.&.) word (resultMask lane)) == Just result
         Nothing -> False) fixtureInputs))]
    | lane <- [Word16Lane,Word32Lane]]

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
           ,(show lane ++ " count64",isLeft (validatePlan (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt 64; _ -> o) p)))
           ,(show lane ++ " count negative",isLeft (validatePlan (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt (-1); _ -> o) p)))
           ,(show lane ++ " wrong byte mask",discriminates lane (change (\o -> if o == OLdcLong 255 then OLdcLong 254 else o) p))
           ,(show lane ++ " wrong shift count",discriminates lane (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt 0; _ -> o) p))
           ,(show lane ++ " wrong identity byte order",discriminates lane (p {pCode =
              take 6 (pCode p) ++ [OLLoad 2,OLStore 4] ++ drop (length (pCode p)-7) (pCode p)}))
           ,(show lane ++ " missing OR refuses stack",isLeft (validatePlan (p {pCode = filter (/=OLOr) (pCode p)}))
              && physical (p {pCode = filter (/=OLOr) (pCode p)}) 0 == Nothing)
           ,(show lane ++ " wrong AND combine",discriminates lane (change (\o -> if o == OLOr then OLAnd else o) p))
           -- Destination masking makes arithmetic-right-shift equivalent.
           -- Pin canonical lushr via expectedCode; never call this a numeric mutant.
           ,(show lane ++ " postmask arithmetic shift equivalent",let q = change (\o -> if o == OLUShr then OLShr else o) p
               in pCode q /= expectedCode lane && validatePlan q == Right ()
                 && all (\word -> physical q word == Just (reference lane word)) fixtureInputs)]
    gate name p = p {pAdmission = (pAdmission p) {aGate = name}}
    change transform p = p {pCode = map transform (pCode p)}
    discriminates lane p = any (\word -> physical p word /= Just (reference lane word)) fixtureInputs

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks ++ targetChoiceChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("Word byte swap: " ++ show (length checks) ++ " controls passed")
    else exitFailure
