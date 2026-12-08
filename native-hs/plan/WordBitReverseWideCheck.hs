-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic source and whole LONG-plan checks, not capture oracles.
-- Strict pinned GHC needs base and family/model/AST/reader/lowerer/encoder.
-- Bounded bit-list/whole-stack models assert the JVM zero-upper-bit choice.
-- NEW native
-- fixture observers compare only defined low bits; no native upper-bit claim.
-- All Haskell execution and original native/JAR qualification remain UNRUN.
-- GATE STATUS: both lanes lower to the canonical fixed @lreverse@ call
-- under the frozen v1.12 gate (18 ops for 32-bit, 16 for 64-bit), inside
-- the frozen limitMaxInstructions = 64, so every code-bearing check runs
-- against the validating projector. The retired 71-op SWAR lowering is
-- pinned below as a cap-refusal regression: the exact old 71-op code
-- still refuses with "code exceeds max_instructions".
module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import WordBitReverseWide (projectWordBitReverseWidePlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

representation :: String
representation = "word"
operation32, operation64 :: String
operation32 = "bitReverse32#"
operation64 = "bitReverse64#"
wanted32, wanted64 :: WantedWorker
wanted32 = WantedWorker "main" "Main" "rawBitReverse32" "v"
wanted64 = WantedWorker "main" "Main" "rawBitReverse64" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID32, topID64, formalID :: AstIdent
topID32 = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawBitReverse32" Nothing Nothing
topID64 = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawBitReverse64" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal32, formal64 :: AstBinder
formal32 = AstBinder formalID [AstRep representation] Nothing
formal64 = AstBinder formalID [AstRep "word64"] Nothing
body32, body64 :: AstExpr
body32 = AstOp (PrimOp operation32) [AstVar formalID] [AstRep representation] Nothing
-- The 64-bit lane rows are all word64: formal, closure result, and body
-- result. A word body or closure result on bitReverse64# refuses.
body64 = AstOp (PrimOp operation64) [AstVar formalID] [AstRep "word64"] Nothing
document32, document64 :: AstDoc
document32 = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID32 [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal32] body32
      (Just [AstRep representation]) Nothing)]] [] [] []
document64 = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID64 [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal64] body64
      (Just [AstRep "word64"]) Nothing)]] [] [] []
project32, project64 :: AstDoc -> Either String Plan
project32 = projectWordBitReverseWidePlan wanted32 method docHash sourceHash
project64 = projectWordBitReverseWidePlan wanted64 method docHash sourceHash
-- Every code-bearing check runs against the validating projector; each
-- assertion below holds only when validatePlan admits the built plan.
accepted32, accepted64 :: AstDoc -> (Plan -> Bool) -> Bool
accepted32 doc test = case project32 doc of
  Right plan -> validatePlan plan == Right () && test plan
  Left _ -> False
accepted64 doc test = case project64 doc of
  Right plan -> validatePlan plan == Right () && test plan
  Left _ -> False
roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan
-- Projector encode then raw decode-then-validate: decodePlan runs the
-- per-op checkGateOp refusal and validatePlan runs gateVocabulary with
-- admitV112, so a Right here means every carried op decoded AND
-- validated under the exact v1.12 gate.
rawDecoded :: Plan -> Either String Plan
rawDecoded plan = do
  decoded <- parseJson (encodePlan plan) >>= decodePlan
  validatePlan decoded
  Right decoded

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

-- Canonical fixed-call expectations: 6 load prologue + fixed @lreverse@
-- middle + 7 terminal. The 32-bit middle reverses the full word then
-- shifts right 32; the 64-bit middle reverses the full word directly.
expectedCode32 :: [Op]
expectedCode32 =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
  ++ [OLLoad 2,OLReverse,OLdcInt 32,OLUShr,OLStore 4]
  ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]
expectedCode64 :: [Op]
expectedCode64 =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
  ++ [OLLoad 2,OLReverse,OLStore 4]
  ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

-- PINNED REGRESSION DATA: the retired exact five-stage LONG lowering
-- (6 prologue + 4*12 masked stages + 10 final half-swap + 7 terminal =
-- 71 ops). It exceeds the frozen limitMaxInstructions = 64 and must
-- keep refusing; it is data here, never emitted by the projector.
retiredIntermediate :: [Op]
retiredIntermediate =
  [OLLoad 2,OLdcInt 1,OLUShr,OLdcLong 1431655765,OLAnd,OLLoad 2,OLdcLong 1431655765,OLAnd,OLdcInt 1,OLShl,OLOr,OLStore 2]
  ++ [OLLoad 2,OLdcInt 2,OLUShr,OLdcLong 858993459,OLAnd,OLLoad 2,OLdcLong 858993459,OLAnd,OLdcInt 2,OLShl,OLOr,OLStore 2]
  ++ [OLLoad 2,OLdcInt 4,OLUShr,OLdcLong 252645135,OLAnd,OLLoad 2,OLdcLong 252645135,OLAnd,OLdcInt 4,OLShl,OLOr,OLStore 2]
  ++ [OLLoad 2,OLdcInt 8,OLUShr,OLdcLong 16711935,OLAnd,OLLoad 2,OLdcLong 16711935,OLAnd,OLdcInt 8,OLShl,OLOr,OLStore 2]
retiredFinal :: [Op]
retiredFinal = [OLLoad 2,OLdcInt 16,OLUShr,OLLoad 2,OLdcLong 65535,OLAnd,OLdcInt 16,OLShl,OLOr,OLStore 4]
retiredCode :: [Op]
retiredCode =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
  ++ retiredIntermediate ++ retiredFinal
  ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("wide32 exact 18-op fixed-call operations", accepted32 document32 (\p -> pCode p == expectedCode32))
  ,("wide32 codec and layout", accepted32 document32 (\p -> roundTrip p
      && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
      && length (pCode p) == 18 && aGate (pAdmission p) == planGateV112))
  ,("wide32 provenance and actual target", accepted32 document32 (\p -> pWorker p == WorkerIdent "main" "Main" "rawBitReverse32" "v"
      && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
      && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV112))
  ,("wide32 top optional ordinal present zero", accepted32
      (mapTop (\b -> b {binderIdent = topID32 {identOrdinal = Just 0}}) document32) roundTrip)
  ,("wide32 top maximum ordinal", accepted32
      (mapTop (\b -> b {binderIdent = topID32 {identOrdinal = Just 2147483647}}) document32) roundTrip)
  ,("wide32 formal maximum ordinal", accepted32
      (changeBothIDs (\i -> i {identOrdinal = Just 2147483647}) document32) roundTrip)
  ,("wide32 formal name not guessed", accepted32
      (changeBothIDs (\i -> i {identName = "different_local"}) document32) roundTrip)
  ,("wide32 exported true", accepted32 (mapTop (\b -> b {binderExported = Just True}) document32) roundTrip)
  ,("wide32 current nonprofiling marker", accepted32
      (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; _ -> error "closure mutation expected AstClosure") document32) roundTrip)
  ,("wide32 maximum canonical method", case projectWordBitReverseWidePlan wanted32
      (method {msName = "b2147483647"}) docHash sourceHash document32 of
      Right plan -> roundTrip plan; Left _ -> False)
  ,("wide32 uppercase hash contract", case projectWordBitReverseWidePlan wanted32 method
      (replicate 64 'A') (replicate 64 'B') document32 of Right plan -> roundTrip plan; Left _ -> False)
  ,("wide64 exact 16-op fixed-call operations", accepted64 document64 (\p -> pCode p == expectedCode64))
  ,("wide64 codec and layout", accepted64 document64 (\p -> roundTrip p
      && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
      && length (pCode p) == 16 && aGate (pAdmission p) == planGateV112))
  ,("wide64 provenance and actual target", accepted64 document64 (\p -> pWorker p == WorkerIdent "main" "Main" "rawBitReverse64" "v"
      && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
      && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV112))
  ,("wide64 top optional ordinal present zero", accepted64
      (mapTop (\b -> b {binderIdent = topID64 {identOrdinal = Just 0}}) document64) roundTrip)
  ,("wide64 top maximum ordinal", accepted64
      (mapTop (\b -> b {binderIdent = topID64 {identOrdinal = Just 2147483647}}) document64) roundTrip)
  ,("wide64 formal maximum ordinal", accepted64
      (changeBothIDs (\i -> i {identOrdinal = Just 2147483647}) document64) roundTrip)
  ,("wide64 formal name not guessed", accepted64
      (changeBothIDs (\i -> i {identName = "different_local"}) document64) roundTrip)
  ,("wide64 exported true", accepted64 (mapTop (\b -> b {binderExported = Just True}) document64) roundTrip)
  ,("wide64 current nonprofiling marker", accepted64
      (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; _ -> error "closure mutation expected AstClosure") document64) roundTrip)
  ,("wide64 maximum canonical method", case projectWordBitReverseWidePlan wanted64
      (method {msName = "b2147483647"}) docHash sourceHash document64 of
      Right plan -> roundTrip plan; Left _ -> False)
  ,("wide64 uppercase hash contract", case projectWordBitReverseWidePlan wanted64 method
      (replicate 64 'A') (replicate 64 'B') document64 of Right plan -> roundTrip plan; Left _ -> False)
  ,("wide64 full-word64 rows reverse edge bits", accepted64 document64 (\p ->
      physical p 0x8000000000000000 == Just 1
        && physical p 1 == Just 0x8000000000000000
        && physical p 0x0123456789abcdef == Just (reference64 0x0123456789abcdef)
        && physical p 0xfedcba9876543210 == Just (reference64 0xfedcba9876543210)))
  ,("PINNED: retired 71-op SWAR lowering still exceeds the 64-op cap",
      accepted32 document32 (\p -> length retiredCode == 71
        && validatePlan (p {pCode = retiredCode}) == Left "code exceeds max_instructions"))]

-- Encode/decode roundtrip regression for the v1.12 wide family: both
-- canonical lreverse lowers must survive an actual projector encode
-- then raw decode with identical code, and the inherited v1.2 WORD
-- ops the lowers carry (lushr with ldc_int counts, land masks) must
-- decode AND validate under the exact v1.12 gate. The retired SWAR
-- cap refusal and the narrow 8/16 refusals are re-pinned here so the
-- roundtrip extension cannot silently drop them.
roundTripChecks :: [(String, Bool)]
roundTripChecks =
  [("wide32 18-op lreverse plan survives projector encode then raw decode with identical code",
      accepted32 document32 (\p -> case parseJson (encodePlan p) >>= decodePlan of
          Right decoded -> decoded == p && pCode decoded == expectedCode32
            && validatePlan decoded == Right ()
          Left _ -> False))
  ,("wide64 16-op lreverse plan survives projector encode then raw decode with identical code",
      accepted64 document64 (\p -> case parseJson (encodePlan p) >>= decodePlan of
          Right decoded -> decoded == p && pCode decoded == expectedCode64
            && validatePlan decoded == Right ()
          Left _ -> False))
  ,("wide32 lushr with ldc_int 32 count decodes and validates under exact v1.12",
      accepted32 document32 (\p -> case rawDecoded p of
          Right decoded -> OLUShr `elem` pCode decoded && OLdcInt 32 `elem` pCode decoded
            && aGate (pAdmission decoded) == planGateV112
          Left _ -> False))
  ,("wide32 inherited land mask decodes and validates under exact v1.12",
      accepted32 document32 (\p ->
          let masked = p {pCode = take 6 (pCode p)
                ++ [OLLoad 2, OLdcLong 4294967295, OLAnd, OLStore 4]
                ++ drop (length (pCode p) - 7) (pCode p)}
          in case parseJson (encodePlan masked) >>= decodePlan of
              Right decoded -> decoded == masked
                && aGate (pAdmission decoded) == planGateV112
                && validatePlan decoded == Right ()
              Left _ -> False))
  ,("PINNED: retired 71-op SWAR lowering still refuses the 64-op cap after raw decode",
      accepted32 document32 (\p ->
          let retired = p {pCode = retiredCode}
          in length retiredCode == 71
            && (parseJson (encodePlan retired) >>= decodePlan) == Right retired
            && validatePlan retired == Left "code exceeds max_instructions"))
  ,("narrow 8/16 primops still refuse both wide lanes",
      all isLeft
        [project32 (setBody (AstOp (PrimOp name) [AstVar formalID] [AstRep representation] Nothing) document32)
          | name <- ["bitReverse8#", "bitReverse16#"]]
      && all isLeft
        [project64 (setBody (AstOp (PrimOp name) [AstVar formalID] [AstRep representation] Nothing) document64)
          | name <- ["bitReverse8#", "bitReverse16#"]])]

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

-- Shared refusal suite, parametrized per lane: the lane's own primop is
-- admitted while every other width (including the sibling wide width
-- passed as otherOp), every envelope mutation, and every target/hash
-- mutation refuses.
laneRefusals :: String -> WantedWorker -> AstDoc -> String -> AstIdent -> AstBinder -> AstExpr -> String -> String
  -> [(String, Bool)]
laneRefusals tag w doc op top fml fmlBody otherRep otherOp =
  let project doc' = projectWordBitReverseWidePlan w method docHash sourceHash doc'
      fmlID = binderIdent fml
  in [("wide " ++ tag ++ " operand fullID " ++ label, isLeft (project
      (setBody (AstOp (PrimOp op) [AstVar (change fmlID)] reps Nothing) doc)))
    | (label, change) <- identityMutations]
  ++ [("wide " ++ tag ++ " invalid same malformed formal " ++ label, isLeft (project (changeBothIDs change doc)))
    | (label, change) <- identityMutations, label `notElem` ["name", "different ordinal"]]
  ++ [("wide " ++ tag ++ " top identity " ++ label, isLeft (project
      (mapTop (\b -> b {binderIdent = change top}) doc)))
    | (label, change) <- identityMutations, label `notElem` ["absent ordinal", "different ordinal"]]
  ++ [("wide " ++ tag ++ " envelope " ++ label, isLeft (project changed)) | (label, changed) <-
    [("missing worker", doc {astItems = []})
    ,("duplicate worker", doc {astItems = astItems doc ++ astItems doc})
    ,("top ordinal cannot disambiguate", doc {astItems = astItems doc
        ++ astItems (mapTop (\b -> b {binderIdent = top {identOrdinal = Just 0}}) doc)})
    ,("string alias", doc {astItems = [AstString (AstBinder top [AstRep "lifted"] (Just False)) "00"]})
    ,("wrong document module", doc {astModule = "Other"})
    ,("wrong document unit", doc {astUnit = "other"})
    ,("wrong version", doc {astVersion = "2.1"})
    ,("top not lifted", mapTop (\b -> b {binderReps = reps}) doc)
    ,("top missing exported", mapTop (\b -> b {binderExported = Nothing}) doc)
    ,("top parent", mapTop (\b -> b {binderIdent = top {identParent = Just "p"}}) doc)
    ,("top invalid ordinal", mapTop (\b -> b {binderIdent = top {identOrdinal = Just (-1)}}) doc)
    ,("formal absent ordinal", changeFormalID (\i -> i {identOrdinal = Nothing}) doc)
    ,("formal exported", mapFormal (\b -> b {binderExported = Just False}) doc)
    ,("empty full formal name", changeBothIDs (\i -> i {identName = ""}) doc)
    ,("formal name bound", changeBothIDs (\i -> i {identName = replicate 1048577 'x'}) doc)
    ,("qualified formal alias", changeBothIDs (\i -> i {identUnit = Just "main", identModule = Just "Main"}) doc)
    ,("matching but wrong row reps", setBody (AstOp (PrimOp op) [AstVar fmlID] [AstRep otherRep] Nothing)
        (mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep otherRep]}; _ -> error "closure mutation expected AstClosure")
          (mapFormal (\b -> b {binderReps = [AstRep otherRep]}) doc)))
    ,("formal wrong rep", mapFormal (\b -> b {binderReps = [AstRep "int"]}) doc)
    ,("closure wrong rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "int"]}; _ -> error "closure mutation expected AstClosure") doc)
    ,("closure missing rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Nothing}; _ -> error "closure mutation expected AstClosure") doc)
    ,("zero arguments", mapRhs (\case r@AstClosure {} -> r {closureArgs = []}; _ -> error "closure mutation expected AstClosure") doc)
    ,("dummy second argument", mapRhs (\case r@AstClosure {} -> r {closureArgs = [fml, fml]}; _ -> error "closure mutation expected AstClosure") doc)
    ,("capture", mapRhs (\case r@AstClosure {} -> r {closureFree = [fmlID]}; _ -> error "closure mutation expected AstClosure") doc)
    ,("updatable", mapRhs (\case r@AstClosure {} -> r {closureUpdate = "updatable"}; _ -> error "closure mutation expected AstClosure") doc)
    ,("dead end", mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; _ -> error "closure mutation expected AstClosure") doc)
    ,("malformed false dead end", mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just False}; _ -> error "closure mutation expected AstClosure") doc)
    ,("profile CAF", mapRhs (\case r@AstClosure {} -> r {closureCcs = "caf"}; _ -> error "closure mutation expected AstClosure") doc)
    ,("profile singleton", mapRhs (\case r@AstClosure {} -> r {closureCcs = "singleton"}; _ -> error "closure mutation expected AstClosure") doc)
    ,("unknown context", mapRhs (\case r@AstClosure {} -> r {closureCcs = "unknown"}; _ -> error "closure mutation expected AstClosure") doc)
    ,("tick", setBody (AstTick "source" fmlBody) doc)
    ,("call", setBody (AstApp top [AstVar fmlID]) doc)
    ,("let", setBody (AstLet False [] fmlBody) doc)
    ,("case", setBody (AstCase fmlBody fml (PrimAlt (AstRep representation)) []) doc)
    ,("literal", setBody (AstLit (FloatBits "00000000")) doc)
    ,("literal argument", setBody (AstOp (PrimOp op) [AstLitArg (FloatBits "00000000")] reps Nothing) doc)
    ,("foreign", setBody (AstOp (PrimCall "unit" op) [AstVar fmlID] reps Nothing) doc)
    ,("wrong result", setBody (AstOp (PrimOp op) [AstVar fmlID] [AstRep "int"] Nothing) doc)
    ,("result tycon", setBody (AstOp (PrimOp op) [AstVar fmlID] reps (Just top)) doc)
    ,("empty group", doc {astItems = [AstBindGroup True []]})
    ,("malformed nonrecursive group", doc {astItems = [AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems doc] ++ concat [bs | AstBindGroup _ bs <- astItems doc])]})
    ,("selection suffix exceeds bound", doc {astItems = astItems doc ++ replicate 65537 (AstString (AstBinder (top {identName = "other"}) [AstRep "addr"] (Just False)) "")})]]
  ++ [("wide " ++ tag ++ " unsupported op " ++ name, isLeft (project
      (setBody (AstOp (PrimOp name) [AstVar fmlID] reps Nothing) doc)))
    | name <- ["bitReverse#","bitReverse8#","bitReverse16#",otherOp,"byteSwap#","byteSwap16#","byteSwap32#",
        "byteSwap64#","not#","and#","bitReverse","bitReverse128#","plusWord#","narrow16Word#"]]
  ++ [("wide " ++ tag ++ " target " ++ name, isLeft (projectWordBitReverseWidePlan w changed docHash sourceHash doc))
    | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
        ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
        ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
  ++ [("wide " ++ tag ++ " bad document hash", isLeft (projectWordBitReverseWidePlan w method "short" sourceHash doc))
     ,("wide " ++ tag ++ " bad source hash", isLeft (projectWordBitReverseWidePlan w method docHash "short" doc))
     ,("wide " ++ tag ++ " wanted namespace", isLeft (projectWordBitReverseWidePlan
         (w {wwNs = "f"}) method docHash sourceHash doc))]
  where
    reps = [AstRep representation]

refusalChecks :: [(String, Bool)]
refusalChecks =
  laneRefusals "32" wanted32 document32 operation32 topID32 formal32 body32 "word64" operation64
  ++ laneRefusals "64" wanted64 document64 operation64 topID64 formal64 body64 "word" operation32
  ++ [("wide32 rejects 64-bit body", isLeft (project32 (setBody body64 document32)))
     ,("wide64 rejects 32-bit body", isLeft (project64 (setBody body32 document64)))
     ,("wide32 rejects word64 formal", isLeft (project32
         (mapFormal (\b -> b {binderReps = [AstRep "word64"]}) document32)))
     ,("wide64 rejects word formal", isLeft (project64
         (mapFormal (\b -> b {binderReps = [AstRep "word"]}) document64)))
     ,("wide32 rejects word64 closure type", isLeft (project32
         (mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word64"]}; _ -> error "closure mutation expected AstClosure") document32)))
     ,("wide64 rejects word body rep", isLeft (project64
         (setBody (AstOp (PrimOp operation64) [AstVar formalID] [AstRep "word"] Nothing) document64)))
     ,("wide64 rejects word closure result", isLeft (project64
         (mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word"]}; _ -> error "closure mutation expected AstClosure") document64)))]

-- Complete physical LONG bank/local/operand-stack model, separate from
-- the source oracle. No Java API or hidden bit-reverse macro is used.
-- The frozen @lreverse@ op reverses the full 64-bit word, exactly like
-- the Java Long.reverse call the adapter replays.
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
    go (OLReverse : rest) (Word n:stack) locals result = go rest (Word (reverseWord n):stack) locals result
    go (OLAnd : rest) (Word b:Word a:stack) locals result = go rest (Word ((.&.) a b):stack) locals result
    go (OLOr : rest) (Word b:Word a:stack) locals result = go rest (Word ((.|.) a b):stack) locals result
    go (OLShl : rest) (Count n:Word a:stack) locals result = go rest (Word (shiftL a (fromInteger n)):stack) locals result
    go (OLUShr : rest) (Count n:Word a:stack) locals result =
      go rest (Word (fromIntegral (shiftR (fromIntegral a :: Word64) (fromInteger n))):stack) locals result
    go (OLShr : rest) (Count n:Word a:stack) locals result = go rest (Word (shiftR a (fromInteger n)):stack) locals result
    go (OLAStore : rest) (Word n:Count 0:Bank:stack) locals _ = go rest stack locals n
    go _ _ _ _ = Nothing

-- Full 64-bit reversal over the integer bit codec, matching Long.reverse.
reverseWord :: Int64 -> Int64
reverseWord n = fromIntegral (go 0 ([0 .. 63] :: [Int]))
  where
    bits = fromIntegral n :: Word64
    -- Total: explicit strict recursion over the bit positions (no lazy 'foldl').
    go :: Word64 -> [Int] -> Word64
    go acc [] = acc
    go acc (i : rest) =
      let acc' = acc * 2 + ((bits `shiftR` i) .&. 1)
      in acc' `seq` go acc' rest

-- Independent integer bit codec: extract least-significant base-2
-- digits, then read that digit list in the opposite bit order.
reference :: Word64 -> Word64
reference word = fromInteger (go 0 (digits width (toInteger word)))
  where
    -- Total: explicit strict recursion over the base-2 digits (no lazy 'foldl').
    go :: Integer -> [Integer] -> Integer
    go acc [] = acc
    go acc (bit : rest) =
      let acc' = acc * 2 + bit
      in acc' `seq` go acc' rest
    digits :: Int -> Integer -> [Integer]
    digits 0 _ = []
    digits n value = mod value 2 : digits (n-1) (div value 2)
reference64 :: Word64 -> Word64
reference64 word = fromInteger (strictFold 0 (digits64 (toInteger word)))
  where
    -- Total: explicit strict recursion over the base-2 digits (no lazy 'foldl').
    strictFold :: Integer -> [Integer] -> Integer
    strictFold acc [] = acc
    strictFold acc (bit : rest) =
      let acc' = acc * 2 + bit
      in acc' `seq` strictFold acc' rest
    digits64 :: Integer -> [Integer]
    digits64 value = go 64 value
      where
        go :: Int -> Integer -> [Integer]
        go 0 _ = []
        go n v = mod v 2 : go (n-1) (div v 2)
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

samples64 :: [Word64]
samples64 = fixtureInputs
  ++ [shiftL 1 bit | bit <- [0..63 :: Int]]
  ++ map fromInteger (take 64 (iterate next 123456789))
  where next n = mod (n*6364136223846793005+1442695040888963407) 18446744073709551616

modelChecks :: [(String,Bool)]
modelChecks =
  [("wide32 bit-list and involution " ++ show word,accepted32 document32 (\p ->
      case physical p word of
        Just result -> result == reference word && physical p result == Just ((.&.) word resultMask)
        Nothing -> False))
    | word <- samples]

modelChecks64 :: [(String,Bool)]
modelChecks64 =
  [("wide64 bit-list and involution " ++ show word,accepted64 document64 (\p ->
      case physical p word of
        Just result -> result == reference64 word && physical p result == Just word
        Nothing -> False))
    | word <- samples64]

-- These are owned target-choice assertions, NOT full-word native oracles.
targetChoiceChecks :: [(String,Bool)]
targetChoiceChecks =
  [("wide32 JVM zero upper bits",accepted32 document32 (\p -> all (\word ->
       case physical p word of Just result -> result <= resultMask; Nothing -> False) fixtureInputs))
  ,("wide32 high input bits ignored",accepted32 document32 (\p -> all (\word ->
       case physical p word of
         Just result -> physical p ((.&.) word resultMask) == Just result
         Nothing -> False) fixtureInputs))
  ,("wide64 full width defined",accepted64 document64 (\p -> all (\word ->
       physical p word == Just (reference64 word)) fixtureInputs))
  ,("wide64 high bits flow through reversal",accepted64 document64 (\p ->
       physical p 0x8000000000000000 == Just 1
       && physical p 1 == Just 0x8000000000000000))]

gateName :: String -> Plan -> Plan
gateName name q = q {pAdmission = (pAdmission q) {aGate = name}}

mutationChecks :: [(String,Bool)]
mutationChecks = case project32 document32 of
  Left _ -> [("wide32 base must project",False)]
  Right p ->
    [("wide old typed gate " ++ g,isLeft (validatePlan (gateName g p))) | g <- [planGate,planGateV11,planGateV12]]
    ++ [("wide old raw gate " ++ g,isLeft (parseJson (encodePlan (gateName g p)) >>= decodePlan)) | g <- [planGate,planGateV11,planGateV12]]
    ++ [("wide unknown raw gate",isLeft (parseJson (encodePlan (gateName "native-plan-future" p)) >>= decodePlan))
       ,("wide reserved mutation",isLeft (validatePlan (p {pReserved = []})))
       ,("wide overlap",isLeft (validatePlan (p {pSlots = [SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})))
       ,("wide uninitialized local",isLeft (validatePlan (change (\o -> if o == OLLoad 2 then OLLoad 8 else o) p)))
       ,("wide RETURN0",isLeft (validatePlan (p {pCode = take (length (pCode p)-2) (pCode p) ++ [OLdcInt 0,OIReturn]})))
       ,("wide op cap",isLeft (validatePlan (p {pCode = pCode p ++ replicate 65 (OLdcLong 0)})))
       ,("wide count64",isLeft (validatePlan (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt 64; _ -> o) p)))
       ,("wide count negative",isLeft (validatePlan (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt (-1); _ -> o) p)))
       ,("wide wrong shift count",discriminates (change (\o -> case o of OLdcInt n | n > 2 -> OLdcInt 0; _ -> o) p))
       ,("wide missing reverse computes shift only",discriminates (p {pCode = filter (/= OLReverse) (pCode p)}))
       ,("wide shift before reverse differs",discriminates (p {pCode =
           take 6 (pCode p) ++ [OLLoad 2,OLdcInt 32,OLUShr,OLReverse,OLStore 4] ++ drop (length (pCode p)-7) (pCode p)}))
       -- Reordering keeps stack discipline but computes the wrong function.
       ,("wide arithmetic shift differs",discriminates (change (\o -> if o == OLUShr then OLShr else o) p))
       -- Unlike the retired masked stages (whose low-width invariant made
       -- the final shift exact), the fixed call can return a negative
       -- word, so arithmetic shift is observably different here.
       ]
    where
      change transform q = q {pCode = map transform (pCode q)}
      discriminates q = any (\word -> physical q word /= Just (reference word)) fixtureInputs

mutationChecks64 :: [(String,Bool)]
mutationChecks64 = case project64 document64 of
  Left _ -> [("wide64 base must project",False)]
  Right p ->
    [("wide64 old typed gate " ++ g,isLeft (validatePlan (gateName g p))) | g <- [planGate,planGateV11,planGateV12]]
    ++ [("wide64 old raw gate " ++ g,isLeft (parseJson (encodePlan (gateName g p)) >>= decodePlan)) | g <- [planGate,planGateV11,planGateV12]]
    ++ [("wide64 identity instead of reverse",discriminates64 (p {pCode =
        take 6 (pCode p) ++ [OLLoad 2,OLStore 4] ++ drop (length (pCode p)-7) (pCode p)}))
       ,("wide64 extra shift narrows",discriminates64 (p {pCode =
        take 6 (pCode p) ++ [OLLoad 2,OLReverse,OLdcInt 32,OLUShr,OLStore 4] ++ drop (length (pCode p)-7) (pCode p)}))]
    where
      discriminates64 q = any (\word -> physical q word /= Just (reference64 word)) fixtureInputs

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ roundTripChecks ++ modelChecks ++ modelChecks64
        ++ mutationChecks ++ mutationChecks64 ++ targetChoiceChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("Word bit reverse wide: " ++ show (length checks) ++ " controls passed")
    else exitFailure
