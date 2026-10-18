-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused typed-plan and physical-method model checks for unsigned nested
-- sized-word bit case trees. Synthetic AstDoc values deliberately omit the
-- caller's full-document validation envelope; they are neither frontend
-- exports nor an independent native oracle. The model interprets the emitted
-- bank/locals/stack and JVM long operations with forward-only branches, using
-- 64-bit wrap like the host long arithmetic; expected results independently
-- use Integer arithmetic modulo 2^N with unsigned comparisons and per-width
-- masked bitwise operations, plus hand-computed high-bit edges.
--
-- Bit-only companion of the accepted sized-word ARITHMETIC lane: every leaf
-- here is and/or/xorWordN#, and every arithmetic plus/sub/times leaf refuses.
-- The arithmetic lane still admits its own trees; neither lane admits the
-- other's leaves. Absent workers and malformed trees refuse as False, never
-- crash or skip: every check below is a total Boolean over a closed list.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-sized-word-bit-case-tree, plan-model, jstg-reader, jstg-lowerer.
-- GHC compilation, fresh fixture capture and native/JAR execution are UNRUN.
-- This checker performs zero child-process, network, or file-write attempts:
-- results go only to stdout/stderr.
module Main (main) where

import Data.Bits ((.&.), (.|.), xor)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.List (findIndex, isInfixOf, sort)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import SizedWordBitCaseTree (projectSizedWordBitCaseTreePlan)
import SizedWordCaseTree (projectSizedWordCaseTreePlan)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

data Width = Width
  { widthRep :: String
  , widthTag :: String
  , widthMask :: Integer
  , widthModulus :: Integer
  , widthWorker :: String
  , widthInputs :: [Integer]
  }

widths :: [Width]
widths =
  [ Width "word8" "Word8" 255 256 "rawNestedWord8Bit"
      [0, 1, 2, 7, 126, 127, 128, 129, 254, 255]
  , Width "word16" "Word16" 65535 65536 "rawNestedWord16Bit"
      [0, 1, 2, 7, 32766, 32767, 32768, 32769, 65534, 65535]
  , Width "word32" "Word32" 4294967295 4294967296 "rawNestedWord32Bit"
      [0, 1, 2, 7, 2147483646, 2147483647, 2147483648, 2147483649, 4294967294, 4294967295]
  ]

narrow8 :: Width
narrow8 = Width "word8" "Word8" 255 256 "rawNestedWord8Bit" []

widthLt, widthEq, widthAnd, widthOr, widthXor :: Width -> String
widthLt width = "lt" ++ widthTag width ++ "#"
widthEq width = "eq" ++ widthTag width ++ "#"
widthAnd width = "and" ++ widthTag width ++ "#"
widthOr width = "or" ++ widthTag width ++ "#"
widthXor width = "xor" ++ widthTag width ++ "#"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

wanted :: Width -> WantedWorker
wanted width = WantedWorker "main" "Main" (widthWorker width) "v"

local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

firstIdent, secondIdent, outerIdent, innerIdent :: AstIdent
firstIdent = local "x" 0
secondIdent = local "y" 1
outerIdent = local "outer" 2
innerIdent = local "inner" 3

topIdent :: Width -> AstIdent
topIdent width = AstIdent BindingEntity (Just "main") (Just "Main")
  "v" (widthWorker width) Nothing Nothing

var :: AstIdent -> AstArg
var = AstVar

formal :: Width -> AstIdent -> AstBinder
formal width ident = AstBinder ident [AstRep (widthRep width)] Nothing

scrut :: String -> AstArg -> AstArg -> AstExpr
scrut opName left right =
  AstOp (PrimOp opName) [left, right] [AstRep "int"] Nothing

leafExpr :: Width -> String -> AstArg -> AstArg -> AstExpr
leafExpr width opName left right =
  AstOp (PrimOp opName) [left, right] [AstRep (widthRep width)] Nothing

caseNode :: AstIdent -> AstExpr -> AstExpr -> AstExpr -> AstExpr
caseNode binder scrutinee yes no =
  AstCase scrutinee (AstBinder binder [AstRep "int"] Nothing)
    (PrimAlt (AstRep "int"))
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes
    , AstAlt DefaultAlt [] no
    ]

-- Full base tree with caller-chosen scrutinee ops: crossings refuse on
-- the operation row, not on missing nesting.
treeWithScrut :: Width -> String -> String -> AstExpr
treeWithScrut width outerOp innerOp = caseNode outerIdent
  (scrut outerOp (var firstIdent) (var secondIdent))
  (leafExpr width (widthAnd width) (var firstIdent) (var secondIdent))
  (caseNode innerIdent
    (scrut innerOp (var firstIdent) (var secondIdent))
    (leafExpr width (widthOr width) (var firstIdent) (var secondIdent))
    (leafExpr width (widthXor width) (var firstIdent) (var secondIdent)))

-- Full base tree with caller-chosen leaves, one per reachable region.
treeWithLeaves :: Width -> String -> String -> String -> AstExpr
treeWithLeaves width outerLeaf innerTaken innerFall = caseNode outerIdent
  (scrut (widthLt width) (var firstIdent) (var secondIdent))
  (leafExpr width outerLeaf (var firstIdent) (var secondIdent))
  (caseNode innerIdent
    (scrut (widthEq width) (var firstIdent) (var secondIdent))
    (leafExpr width innerTaken (var firstIdent) (var secondIdent))
    (leafExpr width innerFall (var firstIdent) (var secondIdent)))

-- Outer lt over the ordered formals; the taken arm is the lt leaf while the
-- DEFAULT arm nests the eq case, so lt/eq/gt each reach a leaf: and on lt,
-- or on eq, xor on gt. Reachability holds by source construction; no
-- optimizer removal is claimed.
baseBody :: Width -> AstExpr
baseBody width = treeWithLeaves width
  (widthAnd width) (widthOr width) (widthXor width)

entryWith :: Width -> [AstBinder] -> Maybe [AstRep] -> String -> AstExpr -> AstBind
entryWith width formals typeReps update body = AstBind
  (AstBinder (topIdent width) [AstRep "lifted"] (Just True))
  (AstClosure update "dont-care" [] formals body typeReps Nothing)

documentWith :: Width -> [AstBinder] -> Maybe [AstRep] -> String -> AstExpr -> AstDoc
documentWith width formals typeReps update body = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [entryWith width formals typeReps update body]] [] [] []

document :: Width -> AstExpr -> AstDoc
document width body = documentWith width
  [formal width firstIdent, formal width secondIdent]
  (Just [AstRep (widthRep width)]) "reentrant" body

base :: Width -> AstDoc
base width = document width (baseBody width)

project :: Width -> AstDoc -> Either String Plan
project width = projectSizedWordBitCaseTreePlan (wanted width) method docHash sourceHash

accepted :: Width -> AstDoc -> (Plan -> Bool) -> Bool
accepted width doc predicate = case project width doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

refusedBecause :: String -> Either String a -> Bool
refusedBecause fragment (Left reason) = fragment `isInfixOf` reason
refusedBecause _ (Right _) = False

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

bankReads :: [Op]
bankReads =
  [ OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  ]

tailCode :: [Op]
tailCode = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

leafCode :: Width -> Op -> [Op]
leafCode width operation =
  [OLLoad 2, OLLoad 4, operation, OLdcLong (widthMask width), OLAnd, OLStore 6]

expectedCode :: Width -> [Op]
expectedCode width =
  [OLabel "entry" [0, 1]] ++ bankReads
  ++ [OLLoad 2, OLLoad 4, OLCmp, OIflt "case_taken_0"]
  ++ [OLLoad 2, OLLoad 4, OLCmp, OIfeq "case_taken_1"]
  ++ leafCode width OLXor
  ++ [OGoto "case_join_1", OLabel "case_taken_1" [0, 1, 2, 4]]
  ++ leafCode width OLOr
  ++ [OLabel "case_join_1" [0, 1, 2, 4, 6]]
  ++ [OGoto "case_join_0", OLabel "case_taken_0" [0, 1, 2, 4]]
  ++ leafCode width OLAnd
  ++ [OLabel "case_join_0" [0, 1, 2, 4, 6]]
  ++ tailCode

-- Physical model: JVM long arithmetic with 64-bit wrap, then LONG bitwise
-- AND narrows the leaf to the unsigned range. Bank1 must remain unchanged.
-- Branches are forward-only; a backward or missing target is malformed.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

isLabel :: String -> Op -> Bool
isLabel target (OLabel label _) = target == label
isLabel _ _ = False

physicalResult :: Plan -> Integer -> Integer -> Either String (Integer, Integer)
physicalResult plan x y =
  toPair <$> go (length code + 1) 0 [] [] (fromIntegral x, fromIntegral y)
  where
    code = pCode plan
    toPair (first, second) = (toInteger first, toInteger second)
    go :: Int -> Int -> [Value] -> [(Int, Int64)] -> (Int64, Int64)
      -> Either String (Int64, Int64)
    go fuel pc stack locals bank
      | fuel <= 0 = Left "physical instruction bound"
      | otherwise = case (drop pc code, stack) of
          (OLabel _ initialized : _, [])
            | initialized == sort (0 : 1 : map fst locals) -> next [] locals bank
          (OALoad 1 : _, _) -> next (FiberValue : stack) locals bank
          (OGetField : _, FiberValue : rest) -> next (BankValue : rest) locals bank
          (OLdcInt value : _, _) -> next (Small value : stack) locals bank
          (OLdcLong value : _, _) -> next (Wide (fromIntegral value) : stack) locals bank
          (OLALoad : _, Small 0 : BankValue : rest) -> next (Wide (fst bank) : rest) locals bank
          (OLALoad : _, Small 1 : BankValue : rest) -> next (Wide (snd bank) : rest) locals bank
          (OLLoad slot : _, _) -> case lookup slot locals of
            Just value -> next (Wide value : stack) locals bank
            Nothing -> Left "uninitialized physical local"
          (OLStore slot : _, Wide value : rest) ->
            next rest ((slot, value) : filter ((/= slot) . fst) locals) bank
          (OLAnd : _, Wide right : Wide left : rest) -> next (Wide (left .&. right) : rest) locals bank
          (OLOr : _, Wide right : Wide left : rest) -> next (Wide (left .|. right) : rest) locals bank
          (OLXor : _, Wide right : Wide left : rest) -> next (Wide (left `xor` right) : rest) locals bank
          (OLCmp : _, Wide right : Wide left : rest) ->
            next (Small (if left < right then -1 else if left > right then 1 else 0) : rest) locals bank
          (OIfeq target : _, Small value : rest) ->
            if value == 0 then jump target rest else next rest locals bank
          (OIflt target : _, Small value : rest) ->
            if value < 0 then jump target rest else next rest locals bank
          (OGoto target : _, _) -> jump target stack
          (OLAStore : _, Wide value : Small 0 : BankValue : rest) ->
            next rest locals (value, snd bank)
          (OIReturn : _, [Small 2]) | pc == length code - 1 -> Right bank
          _ -> Left "malformed physical narrow-word block"
      where
        next = go (fuel - 1) (pc + 1)
        jump target rest = case findIndex (isLabel target) code of
          Just destination | destination > pc -> go (fuel - 1) destination rest locals bank
          _ -> Left "non-forward or missing physical target"

-- Independent source model: evaluate the admitted typed tree with Integer
-- arithmetic modulo 2^N, unsigned comparisons over masked inputs, and
-- per-width masked bitwise operations. Integer arithmetic never wraps the
-- host long, so this oracle is independent of the physical model above.
sourceResult :: Width -> AstExpr -> Integer -> Integer -> Maybe Integer
sourceResult width body x y = eval body
  where
    modulus = widthModulus width
    firstValue = x `mod` modulus
    secondValue = y `mod` modulus
    argument :: AstArg -> Maybe Integer
    argument (AstVar ident)
      | ident == firstIdent = Just firstValue
      | ident == secondIdent = Just secondValue
      | otherwise = Nothing
    argument _ = Nothing
    eval :: AstExpr -> Maybe Integer
    eval (AstCase (AstOp (PrimOp name) args [AstRep "int"] Nothing) _ (PrimAlt (AstRep "int")) alts) = do
      relates <- if name == widthLt width then Just (<)
        else if name == widthEq width then Just (==)
        else Nothing
      ordered <- case args of
        [left, right] -> do
          leftValue <- argument left
          rightValue <- argument right
          Just (relates leftValue rightValue)
        _ -> Nothing
      selected <- selectAlt alts ordered
      eval selected
    eval (AstOp (PrimOp name) args [rep] Nothing)
      | rep == AstRep (widthRep width) = do
          combine <- if name == widthAnd width then Just (.&.)
            else if name == widthOr width then Just (.|.)
            else if name == widthXor width then Just xor
            else Nothing
          case args of
            [left, right] -> do
              leftValue <- argument left
              rightValue <- argument right
              Just ((leftValue `combine` rightValue) `mod` modulus)
            _ -> Nothing
    eval _ = Nothing
    selectAlt :: [AstAlt] -> Bool -> Maybe AstExpr
    selectAlt [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no] ordered =
      Just (if ordered then yes else no)
    selectAlt [AstAlt DefaultAlt [] no, AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] ordered =
      Just (if ordered then yes else no)
    selectAlt _ _ = Nothing

-- The physical interpreter and the source tree evaluate the same closed
-- tree: result and untouched bank must agree exactly.
agree :: Width -> Plan -> Integer -> Integer -> Bool
agree width plan x y = either (const Nothing) Just (physicalResult plan x y)
  == ((,) <$> sourceResult width (baseBody width) x y <*> Just y)

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("exact " ++ widthRep width ++ " nested bit case-tree code",
     accepted width (base width) (\plan -> pCode plan == expectedCode width))
  | width <- widths]
  ++ [("plan limits, slots, admission and roundtrip " ++ widthRep width,
        accepted width (base width) (\plan ->
          length (pCode plan) == length (expectedCode width)
          && length [() | OLabel _ _ <- pCode plan]
            == length [() | OLabel _ _ <- expectedCode width]
          && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
          && pReserved plan == exactReserved
          && pWorker plan == WorkerIdent "main" "Main" (widthWorker width) "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11
          && roundTrip plan))
  | width <- widths]
  ++ [("source model agrees with physical unsigned order and bits " ++ widthRep width,
        accepted width (base width) (\plan ->
          all (\(x, y) -> agree width plan x y) pairs))
  | width <- widths
  , let pairs = [(x, y) | x <- widthInputs width, y <- widthInputs width]]
  ++ [("reversed alternative order preserves semantics " ++ widthRep width,
        accepted width (document width (reverseAlts (baseBody width))) (\plan ->
          case project width (base width) of
            Right original -> pCode plan == pCode original
            Left _ -> False))
  | width <- widths]
  ++ [("fresh unused inner-case binder rename admits",
        accepted narrow8 (document narrow8 (renameInnerBinder (local "renamed" 9) (baseBody narrow8)))
          (\plan -> case project narrow8 (base narrow8) of
            Right original -> pCode plan == pCode original
            Left _ -> False))
     ,("fresh unused outer-case binder rename admits",
        accepted narrow8 (document narrow8 (renameOuterBinder (local "renamed" 9) (baseBody narrow8)))
          (\plan -> case project narrow8 (base narrow8) of
            Right original -> pCode plan == pCode original
            Left _ -> False))
     ,("top canonical ordinal admits",
        accepted narrow8 (withTopIdent (\ident -> ident {identOrdinal = Just 7}) (base narrow8)) roundTrip)
     ,("existing uppercase hex contract", case projectSizedWordBitCaseTreePlan
          (wanted narrow8) method (replicate 64 'A') (replicate 64 'B') (base narrow8) of
            Left _ -> False
            Right plan -> roundTrip plan)]
  where
    reverseAlts :: AstExpr -> AstExpr
    reverseAlts (AstCase scrutinee binder altType alts) = AstCase scrutinee binder altType
      (reverse [AstAlt con binders (reverseAlts rhs) | AstAlt con binders rhs <- alts])
    reverseAlts (AstOp op args reps tycon) = AstOp op args reps tycon
    reverseAlts expression = expression

-- Hand-computed high-bit edges per width: (top,top) takes the eq/or leaf to
-- top, (half,half) takes the eq/or leaf to half, (0,top) takes the lt/and
-- leaf to 0, (top,0) takes the gt/xor leaf to top. Unsigned order across the
-- high bit is the point: signed lcmp over zero-extended carriers agrees.
widthEdges :: Width -> [(Integer, Integer, Integer)]
widthEdges width = [(top, top, top), (half, half, half), (0, top, 0), (top, 0, top)]
  where
    top = widthModulus width - 1
    half = widthModulus width `div` 2

-- Rewrite exactly one emitted-code site for mutation checks. Each helper
-- touches one site of the fixed base shape; anything else refuses
-- structurally at validatePlan or in the interpreter.
mapCode :: (Op -> Op) -> Plan -> Plan
mapCode change plan = plan {pCode = map change (pCode plan)}

truncateMask :: Width -> Op -> Op
truncateMask width op
  | op == OLdcLong (widthMask width) = OLdcLong 15
  | otherwise = op

modelChecks :: [(String, Bool)]
modelChecks =
  [("explicit high-bit edge " ++ widthRep width ++ " " ++ show (left, right),
     accepted width (base width) (\plan ->
       physicalResult plan left right == Right (expected, right)))
  | width <- widths, (left, right, expected) <- widthEdges width]
  -- (top,top) reaches the or leaf: truncating every narrowing mask to 15
  -- truncates the result to 15 while the untouched bank still reads top.
  ++ [("model detects truncated narrowing mask " ++ widthRep width,
        accepted width (base width) (\plan ->
          physicalResult (mapCode (truncateMask width) plan) top top == Right (15, top)))
  | width <- widths, let top = widthModulus width - 1]
  -- Swapping every operand load flips the (7,2) outer branch into the and
  -- leaf over the swapped pair, instead of the xor leaf over (7,2).
  ++ [("model detects swapped operand loads " ++ widthRep width,
        accepted width (base width) (\plan ->
          physicalResult (mapCode swapLoad plan) 7 2 == Right (2, 2)))
  | width <- widths]
  -- (0,top) takes the and leaf to 0; flipping the outer lt branch into an
  -- equality test misses and falls through to the xor leaf: xor(0,top).
  ++ [("model detects inverted outer branch " ++ widthRep width,
        accepted width (base width) (\plan ->
          physicalResult (mapCode invertLt plan) 0 top == Right (top, top)))
  | width <- widths, let top = widthModulus width - 1]
  -- (top,top) takes the or leaf to top; flipping the inner eq branch into a
  -- less-than test misses and falls through to the xor leaf: xor(top,top).
  ++ [("model detects inverted equality branch " ++ widthRep width,
        accepted width (base width) (\plan ->
          physicalResult (mapCode invertEq plan) top top == Right (0, top)))
  | width <- widths, let top = widthModulus width - 1]
  -- (top,0) takes the xor leaf to top; rewriting only the xor leaf into an
  -- and leaf (masks are already OLAnd, so only the leaf changes) gives 0.
  ++ [("model detects wrong xor leaf " ++ widthRep width,
        accepted width (base width) (\plan ->
          physicalResult (mapCode wrongLeaf plan) top 0 == Right (0, 0)))
  | width <- widths, let top = widthModulus width - 1]
  where
    swapLoad (OLLoad 2) = OLLoad 4
    swapLoad (OLLoad 4) = OLLoad 2
    swapLoad operation = operation
    invertLt (OIflt label) = OIfeq label
    invertLt operation = operation
    invertEq (OIfeq label) = OIflt label
    invertEq operation = operation
    wrongLeaf OLXor = OLAnd
    wrongLeaf operation = operation

-- Lane disjointness: the accepted sized-word ARITHMETIC family admits only
-- plus/sub/times leaves, and this bit lane admits only and/or/xor leaves.
-- Neither lane admits the other's trees, and mixed trees refuse on both.
disjointChecks :: [(String, Bool)]
disjointChecks =
  [("arithmetic lane refuses all-bit tree", refused
      (projectSizedWordCaseTreePlan (wanted narrow8) method docHash sourceHash (base narrow8)))
  ,("arithmetic lane still admits original arithmetic tree", case projectSizedWordCaseTreePlan
      (wanted narrow8) method docHash sourceHash arithmeticDoc of
      Right plan -> validatePlan plan == Right () && aGate (pAdmission plan) == planGateV11
      Left _ -> False)
  ,("bit lane refuses all-arithmetic tree", refused (project narrow8 arithmeticDoc))
  ,("v1 gate refuses bitwise raw and manual plans", accepted narrow8 (base narrow8) (\plan ->
      let old = plan {pAdmission = (pAdmission plan) {aGate = planGate}}
      in isLeft (validatePlan old) && isLeft (parseJson (encodePlan old) >>= decodePlan)))]
  ++ [("bit lane refuses mixed leaf " ++ show position, refused (project narrow8 (document narrow8 body)))
     | (position, body) <- zip ([0 ..] :: [Int])
       [treeWithLeaves narrow8 (widthPlus narrow8) (widthOr narrow8) (widthXor narrow8),
        treeWithLeaves narrow8 (widthAnd narrow8) (widthSub narrow8) (widthXor narrow8),
        treeWithLeaves narrow8 (widthAnd narrow8) (widthOr narrow8) (widthTimes narrow8)]]
  ++ [("arithmetic lane refuses mixed leaf " ++ show position, refused
        (projectSizedWordCaseTreePlan (wanted narrow8) method docHash sourceHash
          (document narrow8 body)))
     | (position, body) <- zip ([0 ..] :: [Int])
       [treeWithLeaves narrow8 (widthAnd narrow8) (widthSub narrow8) (widthTimes narrow8),
        treeWithLeaves narrow8 (widthPlus narrow8) (widthOr narrow8) (widthTimes narrow8)]]
  where
    widthPlus width = "plus" ++ widthTag width ++ "#"
    widthSub width = "sub" ++ widthTag width ++ "#"
    widthTimes width = "times" ++ widthTag width ++ "#"
    arithmeticDoc = document narrow8 (treeWithLeaves narrow8
      (widthPlus narrow8) (widthSub narrow8) (widthTimes narrow8))

-- Targeted tree rewrites for negative checks. Each helper touches exactly
-- one site of the fixed base shape; anything else refuses structurally.
onOuterScrutArgs :: ([AstArg] -> [AstArg]) -> AstExpr -> AstExpr
onOuterScrutArgs change (AstCase (AstOp op args reps tycon) binder altType alts) =
  AstCase (AstOp op (change args) reps tycon) binder altType alts
onOuterScrutArgs _ expression = expression

firstOperand :: (AstIdent -> AstIdent) -> [AstArg] -> [AstArg]
firstOperand change (AstVar ident : rest) = AstVar (change ident) : rest
firstOperand _ args = args

-- | Rewrite every first-formal variable reference in an expression, keeping an
-- ordinal mutant consistent across the formal binder and all of its uses.
renameFirstVar :: (AstIdent -> AstIdent) -> AstExpr -> AstExpr
renameFirstVar change = go
  where
    goArg (AstVar ident)
      | ident == firstIdent = AstVar (change ident)
    goArg arg = arg
    go (AstApp fun args) = AstApp (changeFun fun) (map goArg args)
    go (AstLit lit) = AstLit lit
    go (AstCon con args reps) = AstCon (changeFun con) (map goArg args) reps
    go (AstOp op args reps tycon) = AstOp op (map goArg args) reps tycon
    go (AstCase scrutinee binder altType alts) =
      AstCase (go scrutinee) binder altType (map goAlt alts)
    go (AstLet rec binds body) = AstLet rec binds (go body)
    go (AstLetNoEscape rec binds body) = AstLetNoEscape rec binds (go body)
    go (AstTick name body) = AstTick name (go body)
    goAlt (AstAlt con binders rhs) = AstAlt con binders (go rhs)
    changeFun ident
      | ident == firstIdent = change ident
      | otherwise = ident

onOuterTaken :: (AstExpr -> AstExpr) -> AstExpr -> AstExpr
onOuterTaken change (AstCase scrutinee binder altType
  [AstAlt taken takenBinders yes, AstAlt DefaultAlt fallBinders no]) =
    AstCase scrutinee binder altType
      [AstAlt taken takenBinders (change yes), AstAlt DefaultAlt fallBinders no]
onOuterTaken change (AstCase scrutinee binder altType
  [AstAlt DefaultAlt fallBinders no, AstAlt taken takenBinders yes]) =
    AstCase scrutinee binder altType
      [AstAlt DefaultAlt fallBinders no, AstAlt taken takenBinders (change yes)]
onOuterTaken _ expression = expression

onOuterFall :: (AstExpr -> AstExpr) -> AstExpr -> AstExpr
onOuterFall change (AstCase scrutinee binder altType
  [AstAlt taken takenBinders yes, AstAlt DefaultAlt fallBinders no]) =
    AstCase scrutinee binder altType
      [AstAlt taken takenBinders yes, AstAlt DefaultAlt fallBinders (change no)]
onOuterFall change (AstCase scrutinee binder altType
  [AstAlt DefaultAlt fallBinders no, AstAlt taken takenBinders yes]) =
    AstCase scrutinee binder altType
      [AstAlt DefaultAlt fallBinders (change no), AstAlt taken takenBinders yes]
onOuterFall _ expression = expression

renameOuterBinder :: AstIdent -> AstExpr -> AstExpr
renameOuterBinder ident (AstCase scrutinee (AstBinder _ reps exported) altType alts) =
  AstCase scrutinee (AstBinder ident reps exported) altType alts
renameOuterBinder _ expression = expression

renameInnerBinder :: AstIdent -> AstExpr -> AstExpr
renameInnerBinder ident = onOuterFall (renameOuterBinder ident)

withOuterScrutCall :: AstExpr -> AstExpr
withOuterScrutCall (AstCase (AstOp _ args reps tycon) binder altType alts) =
  AstCase (AstOp (PrimCall "f" "g") args reps tycon) binder altType alts
withOuterScrutCall expression = expression

withOuterScrutReps :: [AstRep] -> AstExpr -> AstExpr
withOuterScrutReps reps (AstCase (AstOp op args _ tycon) binder altType alts) =
  AstCase (AstOp op args reps tycon) binder altType alts
withOuterScrutReps _ expression = expression

withLeafReps :: [AstRep] -> AstExpr -> AstExpr
withLeafReps reps (AstOp op args _ tycon) = AstOp op args reps tycon
withLeafReps _ expression = expression

withLeafArgs :: [AstArg] -> AstExpr -> AstExpr
withLeafArgs args (AstOp op _ reps tycon) = AstOp op args reps tycon
withLeafArgs _ expression = expression

withOuterAlts :: [AstAlt] -> AstExpr -> AstExpr
withOuterAlts alts (AstCase scrutinee binder altType _) =
  AstCase scrutinee binder altType alts
withOuterAlts _ expression = expression

outerAlts :: AstExpr -> [AstAlt]
outerAlts (AstCase _ _ _ alts) = alts
outerAlts _ = []

withOuterAltType :: AstAltType -> AstExpr -> AstExpr
withOuterAltType altType (AstCase scrutinee binder _ alts) =
  AstCase scrutinee binder altType alts
withOuterAltType _ expression = expression

withTopIdent :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
withTopIdent change doc = doc {astItems = map update (astItems doc)}
  where
    update (AstBindGroup recursive binds) = AstBindGroup recursive
      [AstBind (binder {binderIdent = change (binderIdent binder)}) rhs
      | AstBind binder rhs <- binds]
    update item = item

withFirstFormal :: (AstIdent -> AstIdent) -> Width -> AstExpr -> AstDoc
withFirstFormal change width body = documentWith width
  [AstBinder (change firstIdent) [AstRep (widthRep width)] Nothing
  ,formal width secondIdent]
  (Just [AstRep (widthRep width)]) "reentrant" body

withFormalReps :: [AstRep] -> Width -> AstExpr -> AstDoc
withFormalReps reps width body = documentWith width
  [AstBinder firstIdent reps Nothing, formal width secondIdent]
  (Just [AstRep (widthRep width)]) "reentrant" body

withFree :: Width -> [AstIdent] -> AstExpr -> AstDoc
withFree width free body = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder (topIdent width) [AstRep "lifted"] (Just True))
    (AstClosure "reentrant" "dont-care" free
      [formal width firstIdent, formal width secondIdent]
      body (Just [AstRep (widthRep width)]) Nothing)]] [] [] []

withRhs :: Width -> AstRhs -> AstDoc
withRhs width rhs = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder (topIdent width) [AstRep "lifted"] (Just True)) rhs]] [] [] []

twoEntryDoc :: AstDoc -> AstDoc -> AstDoc
twoEntryDoc first second = first {astItems = astItems first ++ astItems second}

litWord8 :: AstArg
litWord8 = AstLitArg (NumberLiteral "word8" "1")

ghostBinder :: AstBinder
ghostBinder = AstBinder (local "ghost" 9) [AstRep "int"] Nothing

-- Eight nested cases exceed the label cap at the eighth index.
chain :: Width -> Int -> AstDoc
chain width count = document width (go 0 count 4)
  where
    go :: Int -> Int -> Integer -> AstExpr
    go _ 0 _ = leafExpr width (widthAnd width) (var firstIdent) (var secondIdent)
    go index remaining ordinal = caseNode (local ("branch" ++ show index) ordinal)
      (scrut (widthLt width) (var firstIdent) (var secondIdent))
      (go (index + 1) (remaining - 1) (ordinal + 1))
      (leafExpr width (widthOr width) (var firstIdent) (var secondIdent))

-- Bind a variable on the outer taken arm, keeping both right-hand sides.
bindOuterTaken :: AstExpr -> AstExpr
bindOuterTaken (AstCase scrutinee binder altType alts) =
  AstCase scrutinee binder altType (map addBind alts)
  where
    addBind (AstAlt taken@(LitAlt (NumberLiteral "int" "1")) [] rhs) =
      AstAlt taken [ghostBinder] rhs
    addBind alt = alt
bindOuterTaken expression = expression

treeNegatives :: [(String, AstDoc)]
treeNegatives =
  [ ("leaf-only body must nest",
      document narrow8 (leafExpr narrow8 (widthAnd narrow8) (var firstIdent) (var secondIdent)))
  , ("single case without nesting", document narrow8 (caseNode outerIdent
      (scrut (widthLt narrow8) (var firstIdent) (var secondIdent))
      (leafExpr narrow8 (widthAnd narrow8) (var firstIdent) (var secondIdent))
      (leafExpr narrow8 (widthXor narrow8) (var firstIdent) (var secondIdent))))
  , ("reversed scrutinee operands",
      document narrow8 (onOuterScrutArgs reverse (baseBody narrow8)))
  , ("repeated scrutinee operand",
      document narrow8 (onOuterScrutArgs (\args -> case args of
        (first : _) -> [first, first]
        _ -> args) (baseBody narrow8)))
  , ("literal scrutinee operand",
      document narrow8 (onOuterScrutArgs (const [litWord8, var secondIdent]) (baseBody narrow8)))
  , ("reversed outer leaf operands",
      document narrow8 (onOuterTaken (withLeafArgs [var secondIdent, var firstIdent]) (baseBody narrow8)))
  , ("reversed inner taken leaf operands",
      document narrow8 (onOuterFall (onOuterTaken (withLeafArgs [var secondIdent, var firstIdent])) (baseBody narrow8)))
  , ("reversed inner fall leaf operands",
      document narrow8 (onOuterFall (onOuterFall (withLeafArgs [var secondIdent, var firstIdent])) (baseBody narrow8)))
  , ("outer binder duplicates formal",
      document narrow8 (renameOuterBinder firstIdent (baseBody narrow8)))
  , ("inner binder reuses outer binder",
      document narrow8 (renameInnerBinder outerIdent (baseBody narrow8)))
  , ("inner binder duplicates formal",
      document narrow8 (renameInnerBinder secondIdent (baseBody narrow8)))
  , ("leaf uses outer case binder as operand",
      document narrow8 (onOuterTaken (withLeafArgs [var outerIdent, var secondIdent]) (baseBody narrow8)))
  , ("closure type_reps cross the formal width",
      documentWith narrow8 [formal narrow8 firstIdent, formal narrow8 secondIdent]
        (Just [AstRep "word16"]) "reentrant" (baseBody narrow8))
  , ("scrutinee result_reps cross to narrow",
      document narrow8 (withOuterScrutReps [AstRep "word8"] (baseBody narrow8)))
  , ("leaf result_reps cross to int",
      document narrow8 (onOuterTaken (withLeafReps [AstRep "int"]) (baseBody narrow8)))
  , ("alternative binds a variable",
      document narrow8 (bindOuterTaken (baseBody narrow8)))
  , ("alternative tag is int 2",
      document narrow8 (withOuterAlts [AstAlt (LitAlt (NumberLiteral "int" "2")) []
        (leafExpr narrow8 (widthAnd narrow8) (var firstIdent) (var secondIdent)),
        AstAlt DefaultAlt [] (leafExpr narrow8 (widthXor narrow8) (var firstIdent) (var secondIdent))] (baseBody narrow8)))
  , ("alternative con is data",
      document narrow8 (withOuterAlts [AstAlt (DataAlt firstIdent) []
        (leafExpr narrow8 (widthAnd narrow8) (var firstIdent) (var secondIdent)),
        AstAlt DefaultAlt [] (leafExpr narrow8 (widthXor narrow8) (var firstIdent) (var secondIdent))] (baseBody narrow8)))
  , ("alternative type crosses to narrow",
      document narrow8 (withOuterAltType (PrimAlt (AstRep "word8")) (baseBody narrow8)))
  , ("single alternative",
      document narrow8 (withOuterAlts (take 1 (outerAlts (baseBody narrow8))) (baseBody narrow8)))
  , ("two taken alternatives",
      document narrow8 (withOuterAlts
        [ AstAlt (LitAlt (NumberLiteral "int" "1")) []
            (leafExpr narrow8 (widthAnd narrow8) (var firstIdent) (var secondIdent))
        , AstAlt (LitAlt (NumberLiteral "int" "1")) []
            (leafExpr narrow8 (widthOr narrow8) (var firstIdent) (var secondIdent))
        ] (baseBody narrow8)))
  ]
  ++ [("unsupported outer scrutinee " ++ name,
        document narrow8 (treeWithScrut narrow8 name (widthEq narrow8)))
     | name <- ["gtWord8#", "neWord8#", "geWord8#", "leWord8#", "plusWord8#",
         "andWord8#", "plusWord#", "ltWord#", "and#", "ltWord16#", "eqWord32#",
         "ltWord64#", "wordToWord8#", "narrow8Word#", "andWord8", "uncheckedShiftLWord8#"]]
  ++ [("unsupported inner scrutinee " ++ name,
        document narrow8 (treeWithScrut narrow8 (widthLt narrow8) name))
     | name <- ["gtWord8#", "andWord16#", "eqWord#", "orWord8#"]]
  ++ [("unsupported outer leaf " ++ name,
        document narrow8 (treeWithLeaves narrow8 name (widthOr narrow8) (widthXor narrow8)))
     | name <- ["eqWord8#", "gtWord8#", "plusWord8#", "subWord8#", "timesWord8#",
         "plusWord#", "and#", "or#", "andWord16#", "orWord32#",
         "wordToWord8#", "narrow8Word#", "notWord8#", "andWord8"]]
  ++ [("unsupported inner taken leaf " ++ name,
        document narrow8 (treeWithLeaves narrow8 (widthAnd narrow8) name (widthXor narrow8)))
     | name <- ["eqWord8#", "gtWord8#", "plusWord8#", "subWord8#", "timesWord8#",
         "plusWord#", "and#", "or#", "andWord16#", "orWord32#",
         "wordToWord8#", "narrow8Word#", "notWord8#", "andWord8"]]
  ++ [("unsupported inner fall leaf " ++ name,
        document narrow8 (treeWithLeaves narrow8 (widthAnd narrow8) (widthOr narrow8) name))
     | name <- ["eqWord8#", "gtWord8#", "plusWord8#", "subWord8#", "timesWord8#",
         "plusWord#", "and#", "or#", "andWord16#", "orWord32#",
         "wordToWord8#", "narrow8Word#", "notWord8#", "andWord8"]]

crossedNegatives :: [(Width, String, AstDoc)]
crossedNegatives =
  [(narrow, "crossed " ++ widthRep narrow ++ " outer " ++ op,
     document narrow (treeWithScrut narrow op (widthEq narrow)))
  | narrow <- widths, wide <- widths, widthRep wide /= widthRep narrow
  , op <- [widthLt wide, widthEq wide]]
  ++ [(narrow, "crossed " ++ widthRep narrow ++ " inner " ++ op,
        document narrow (treeWithScrut narrow (widthLt narrow) op))
     | narrow <- widths, wide <- widths, widthRep wide /= widthRep narrow
     , op <- [widthLt wide, widthEq wide]]
  ++ [(narrow, "crossed " ++ widthRep narrow ++ " outer leaf " ++ op,
        document narrow (treeWithLeaves narrow op (widthOr narrow) (widthXor narrow)))
     | narrow <- widths, wide <- widths, widthRep wide /= widthRep narrow
     , op <- [widthAnd wide, widthOr wide, widthXor wide]]
  ++ [(narrow, "crossed " ++ widthRep narrow ++ " inner taken leaf " ++ op,
        document narrow (treeWithLeaves narrow (widthAnd narrow) op (widthXor narrow)))
     | narrow <- widths, wide <- widths, widthRep wide /= widthRep narrow
     , op <- [widthAnd wide, widthOr wide, widthXor wide]]
  ++ [(narrow, "crossed " ++ widthRep narrow ++ " inner fall leaf " ++ op,
        document narrow (treeWithLeaves narrow (widthAnd narrow) (widthOr narrow) op))
     | narrow <- widths, wide <- widths, widthRep wide /= widthRep narrow
     , op <- [widthAnd wide, widthOr wide, widthXor wide]]
  ++ [(narrow, "mixed " ++ widthRep narrow ++ "/" ++ widthRep wide ++ " formals",
        documentWith narrow [formal narrow firstIdent, formal wide secondIdent]
          (Just [AstRep (widthRep narrow)]) "reentrant" (baseBody narrow))
     | narrow <- widths, wide <- widths, widthRep wide /= widthRep narrow]

shapeNegatives :: [(String, AstDoc)]
shapeNegatives =
  [("capture", withFree narrow8 [firstIdent] (baseBody narrow8))
  ,("nonclosure", withRhs narrow8 (AstConRhs "con" (topIdent narrow8) [] Nothing))
  ,("wrong scrutinee operation kind",
      document narrow8 (withOuterScrutCall (baseBody narrow8)))
  ,("bad document version", (base narrow8) {astVersion = "2.1-draft"})
  ,("empty document unit", (base narrow8) {astUnit = ""})
  ,("empty document module", (base narrow8) {astModule = ""})
  ,("empty bindings", (base narrow8) {astItems = []})
  ,("ambiguous worker", twoEntryDoc doc doc)
  ,("ordinal ambiguity", twoEntryDoc doc
      (withTopIdent (\ident -> ident {identOrdinal = Just 1}) doc))
  ,("matching string refuses", doc {astItems =
      [AstString (AstBinder (topIdent narrow8) [AstRep "lifted"] (Just True)) "payload"]})
  ,("top name differs",
      withTopIdent (\ident -> ident {identName = "different"}) doc)
  ,("top namespace differs",
      withTopIdent (\ident -> ident {identNamespace = "f"}) doc)
  ,("top entity differs",
      withTopIdent (\ident -> ident {identEntity = ConstructorEntity}) doc)
  ,("top parent present",
      withTopIdent (\ident -> ident {identParent = Just "P"}) doc)
  ,("top unit differs",
      withTopIdent (\ident -> ident {identUnit = Just "other"}) doc)
  ,("top module differs",
      withTopIdent (\ident -> ident {identModule = Just "Other"}) doc)
  ,("malformed top ordinal",
      withTopIdent (\ident -> ident {identOrdinal = Just 2147483648}) doc)
  ,("formal name differs",
      withFirstFormal (\ident -> ident {identName = "different"}) narrow8 (baseBody narrow8))
  ,("formal namespace differs",
      withFirstFormal (\ident -> ident {identNamespace = "f"}) narrow8 (baseBody narrow8))
  ,("formal entity differs",
      withFirstFormal (\ident -> ident {identEntity = ConstructorEntity}) narrow8 (baseBody narrow8))
  ,("formal parent present",
      withFirstFormal (\ident -> ident {identParent = Just "P"}) narrow8 (baseBody narrow8))
  ,("qualified formal is not local",
      withFirstFormal (\ident -> ident {identUnit = Just "main", identModule = Just "Main"})
        narrow8 (baseBody narrow8))
  ,("formal dropped ord",
      withFirstFormal (\ident -> ident {identOrdinal = Nothing}) narrow8 (baseBody narrow8))
  ,("formal negative ordinal",
      withFirstFormal (\ident -> ident {identOrdinal = Just (-1)}) narrow8 (baseBody narrow8))
  ,("formal oversized ordinal",
      withFirstFormal (\ident -> ident {identOrdinal = Just 2147483648}) narrow8 (baseBody narrow8))
  ,("operand name differs",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identName = "different"})) (baseBody narrow8)))
  ,("operand namespace differs",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identNamespace = "f"})) (baseBody narrow8)))
  ,("operand entity differs",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identEntity = ConstructorEntity})) (baseBody narrow8)))
  ,("operand parent present",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identParent = Just "P"})) (baseBody narrow8)))
  ,("operand changed ord",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identOrdinal = Just 1})) (baseBody narrow8)))
  ,("operand dropped ord",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identOrdinal = Nothing})) (baseBody narrow8)))
  ,("operand negative ordinal",
      document narrow8 (onOuterScrutArgs
        (firstOperand (\ident -> ident {identOrdinal = Just (-1)})) (baseBody narrow8)))
  ,("inner binder namespace differs",
      document narrow8 (renameInnerBinder (innerIdent {identNamespace = "f"}) (baseBody narrow8)))
  ,("inner binder entity differs",
      document narrow8 (renameInnerBinder (innerIdent {identEntity = ConstructorEntity}) (baseBody narrow8)))
  ,("inner binder parent present",
      document narrow8 (renameInnerBinder (innerIdent {identParent = Just "P"}) (baseBody narrow8)))
  ,("qualified inner binder is not local",
      document narrow8 (renameInnerBinder
        (innerIdent {identUnit = Just "main", identModule = Just "Main"}) (baseBody narrow8)))
  ,("inner binder dropped ord",
      document narrow8 (renameInnerBinder (innerIdent {identOrdinal = Nothing}) (baseBody narrow8)))
  ,("inner binder negative ordinal",
      document narrow8 (renameInnerBinder (innerIdent {identOrdinal = Just (-1)}) (baseBody narrow8)))
  ,("outer binder namespace differs",
      document narrow8 (renameOuterBinder (outerIdent {identNamespace = "f"}) (baseBody narrow8)))
  ,("outer binder entity differs",
      document narrow8 (renameOuterBinder (outerIdent {identEntity = ConstructorEntity}) (baseBody narrow8)))
  ,("outer binder parent present",
      document narrow8 (renameOuterBinder (outerIdent {identParent = Just "P"}) (baseBody narrow8)))
  ,("qualified outer binder is not local",
      document narrow8 (renameOuterBinder
        (outerIdent {identUnit = Just "main", identModule = Just "Main"}) (baseBody narrow8)))
  ,("outer binder dropped ord",
      document narrow8 (renameOuterBinder (outerIdent {identOrdinal = Nothing}) (baseBody narrow8)))
  ]
  ++ [("consistent invalid local ordinal " ++ show ordinal,
        withFirstFormal (\ident -> ident {identOrdinal = Just ordinal}) narrow8
          (renameFirstVar (\ident -> ident {identOrdinal = Just ordinal})
            (baseBody narrow8)))
     | ordinal <- [-1, 2147483648]]
  ++ [("formal rep " ++ rep, withFormalReps [AstRep rep] narrow8 (baseBody narrow8))
     | rep <- ["int", "word", "word16", "word64", "float", "lifted", "void"]]
  ++ [("closure type_reps " ++ rep, documentWith narrow8
        [formal narrow8 firstIdent, formal narrow8 secondIdent]
        (Just [AstRep rep]) "reentrant" (baseBody narrow8))
     | rep <- ["int", "word", "word16", "word64", "float", "lifted", "void"]]
  ++ [("scrutinee result_reps " ++ rep,
        document narrow8 (withOuterScrutReps [AstRep rep] (baseBody narrow8)))
     | rep <- ["word8", "word", "word16", "word64", "float", "lifted", "void"]]
  ++ [("leaf result_reps " ++ rep,
        document narrow8 (onOuterTaken (withLeafReps [AstRep rep]) (baseBody narrow8)))
     | rep <- ["int", "word", "word16", "word64", "float", "lifted", "void"]]
  ++ [("wrong top reps",
        (base narrow8) {astItems = [AstBindGroup False [AstBind
          (AstBinder (topIdent narrow8) [AstRep "word8"] (Just True))
          ((case astItems (base narrow8) of
            [AstBindGroup _ [AstBind _ rhs]] -> rhs
            _ -> AstConRhs "con" (topIdent narrow8) [] Nothing))]]})
     ,("empty formal reps", withFormalReps [] narrow8 (baseBody narrow8))
     ,("multi scrutinee result_reps",
        document narrow8 (withOuterScrutReps [AstRep "int", AstRep "int"] (baseBody narrow8)))]
  ++ [("wrong update " ++ mode, documentWith narrow8
        [formal narrow8 firstIdent, formal narrow8 secondIdent]
        (Just [AstRep (widthRep narrow8)]) mode (baseBody narrow8))
     | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body is application",
        document narrow8 (AstApp firstIdent [var secondIdent]))
     ,("body is literal",
        document narrow8 (AstLit (NumberLiteral "int" "0")))
     ,("body is constructor",
        document narrow8 (AstCon firstIdent [var secondIdent] [[AstRep "word8"]]))
     ,("body is let",
        document narrow8 (AstLet False [] (leafExpr narrow8 (widthAnd narrow8)
          (var firstIdent) (var secondIdent))))]
  ++ [("formal arity " ++ show (length args), documentWith narrow8 args
        (Just [AstRep (widthRep narrow8)]) "reentrant" (baseBody narrow8))
     | args <- [[], [formal narrow8 firstIdent],
         [formal narrow8 firstIdent, formal narrow8 secondIdent, formal narrow8 (local "z" 4)]]]
  ++ [("scrutinee arity " ++ show (length args),
        document narrow8 (onOuterScrutArgs (const args) (baseBody narrow8)))
     | args <- [[], [var firstIdent],
         [var firstIdent, var secondIdent, var firstIdent]]]
  where
    doc = base narrow8

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed bank refusal " ++ show (x, y), refused
      (projectSizedWordBitCaseTreePlan (wanted narrow8) (method {msBankX = x, msBankY = y})
        docHash sourceHash (base narrow8)))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2)]]
  ++ [("hash refusal " ++ show hash, refused (projectSizedWordBitCaseTreePlan
        (wanted narrow8) method hash sourceHash (base narrow8)))
     | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectSizedWordBitCaseTreePlan
        (wanted narrow8) method docHash "bad" (base narrow8)))]
  ++ [("method name refusal " ++ name, refused
        (projectSizedWordBitCaseTreePlan (wanted narrow8) (method {msName = name})
          docHash sourceHash (base narrow8)))
     | name <- ["", "b", "b-1", "b+1", "entry", "b\x0661"]]
  ++ [("method owner refusal " ++ owner, refused
        (projectSizedWordBitCaseTreePlan (wanted narrow8) (method {msOwner = owner})
          docHash sourceHash (base narrow8)))
     | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity refusal " ++ name, refused
        (projectSizedWordBitCaseTreePlan different method docHash sourceHash (base narrow8)))
     | (name, different) <- [("unit", (wanted narrow8) {wwUnit = "other"})
        ,("module", (wanted narrow8) {wwModule = "Other"})
        ,("name", (wanted narrow8) {wwName = "other"})
        ,("ns", (wanted narrow8) {wwNs = "f"})]]

layoutChecks :: [(String, Bool)]
layoutChecks = case project narrow8 (base narrow8) of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [("overlapping long slots", refused (validatePlan (plan {pSlots =
        [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
    ,("upper TOP load", refused (validatePlan (plan {pCode =
        map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
    ,("uninitialized result", refused (validatePlan (plan {pCode =
        filter (/= OLStore 6) (pCode plan)})))
    ,("INT mask type", refused (validatePlan (plan {pCode =
        map (\op -> if op == OLdcLong 255 then OLdcInt 255 else op) (pCode plan)})))
    ,("missing mask operand", refused (validatePlan (plan {pCode =
        filter (/= OLdcLong 255) (pCode plan)})))
    ,("old gate cannot admit land", refused (validatePlan
        (plan {pAdmission = (pAdmission plan) {aGate = planGate}})))
    ,("old raw gate cannot decode land", refused (parseJson (encodePlan (plan {pAdmission =
        (pAdmission plan) {aGate = planGate}})) >>= decodePlan))
    ,("return code malformed", case reverse (pCode plan) of
       [] -> False -- Unexpected empty code must fail this control.
       _ : prefix -> refused (validatePlan (plan {pCode = reverse prefix ++ [OLdcInt 0, OIReturn]})))
    ,("instruction cap", refused (validatePlan
        (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ,("slot cap", refused (validatePlan
        (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    ]

-- Per-level emission cost is 7 ops (two loads, compare, branch, goto, two
-- labels) over the 18-op fixed frame plus 6-op leaves: chain 3 fits at 63
-- ops, chain 4 exceeds the 64-op instruction cap at 76 ops, and chain 8 reaches the
-- eighth case index, which exceeds the 16-label traversal cap first.
resourceChecks :: [(String, Bool)]
resourceChecks =
  [("three cases fit instruction cap", accepted narrow8 (chain narrow8 3) roundTrip)
  ,("four cases hit instruction cap", refusedBecause "instruction cap"
      (project narrow8 (chain narrow8 4)))
  ,("seven cases pass label guard before instruction cap", refusedBecause "instruction cap"
      (project narrow8 (chain narrow8 7)))
  ,("eight cases hit label traversal cap", refusedBecause "label/traversal cap"
      (project narrow8 (chain narrow8 8)))
  ,("selected worker at exact traversal budget", accepted narrow8 atBudget roundTrip)
  ,("selected worker cannot hide exhausted traversal", refusedBecause "selection bound"
      (project narrow8 overBudget))
  ]
  where
    filler = AstString (AstBinder ((topIdent narrow8) {identName = "unselected"}) [] Nothing) ""
    atBudget = (base narrow8) {astItems = astItems (base narrow8) ++ replicate 65535 filler}
    overBudget = (base narrow8) {astItems = astItems (base narrow8) ++ replicate 65536 filler}

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ disjointChecks
        ++ [(name, refused (project narrow8 doc)) | (name, doc) <- treeNegatives]
        ++ [(name, refused (project width doc)) | (width, name, doc) <- crossedNegatives]
        ++ [(name, refused (project narrow8 doc)) | (name, doc) <- shapeNegatives]
        ++ parameterChecks ++ layoutChecks ++ resourceChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("SizedWordBitCaseTreeCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
