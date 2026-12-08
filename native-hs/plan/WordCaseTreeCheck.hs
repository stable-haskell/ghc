-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure typed-plan and physical-model checks, not capture or qualification.
-- Fresh pinned-GHC output remains the independent native oracle.
module Main (main) where

import Control.Monad (unless)
import Data.Bits (xor)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.List (findIndex, sort)
import Data.Word (Word64)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordCaseTree (projectWordCaseTreePlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawNestedWord" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

first, second, outerId, innerId, topId :: AstIdent
first = local "x" 0
second = local "y" 1
outerId = local "outer" 2
innerId = local "inner" 3
topId = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawNestedWord" Nothing Nothing

wordArg :: AstArg
wordArg = AstLitArg (NumberLiteral "word" "0")
var :: AstIdent -> AstArg
var = AstVar
wordOp :: String -> [AstArg] -> AstExpr
wordOp name args = AstOp (PrimOp name) args [AstRep "word"] Nothing
intOp :: String -> [AstArg] -> AstExpr
intOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

caseNode :: AstIdent -> String -> [AstArg] -> AstExpr -> AstExpr -> AstExpr
caseNode identity name args yes no =
  AstCase (intOp name args) (AstBinder identity [AstRep "int"] Nothing)
    (PrimAlt (AstRep "int"))
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes
    , AstAlt DefaultAlt [] no
    ]

baseBody :: AstExpr
baseBody = caseNode outerId "ltWord#" [var first, var second]
  (caseNode innerId "eqWord#" [var first, wordArg]
    (wordOp "plusWord#" [var first, var second])
    (wordOp "minusWord#" [var first, var second]))
  (wordOp "timesWord#" [var first, var second])

document :: AstExpr -> AstDoc
document body = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder topId [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" []
      [AstBinder first [AstRep "word"] Nothing, AstBinder second [AstRep "word"] Nothing]
      body (Just [AstRep "word"]) Nothing)]] [] [] []

base :: AstDoc
base = document baseBody

project :: AstDoc -> Either String Plan
project = projectWordCaseTreePlan wanted method docHash sourceHash

accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Right plan -> validatePlan plan == Right () && predicate plan
  Left _ -> False

refused :: Either String a -> Bool
refused (Left reason) = not (null reason)
refused (Right _) = False

roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

bankReads :: [Op]
bankReads =
  [ OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  ]

biased :: Int -> [Op]
biased slot = [OLLoad slot, OLdcLong (-9223372036854775808), OLXor]

ltWordArgs :: [Op]
ltWordArgs = biased 2 ++ biased 4 ++ [OLCmp, OIflt "case_taken_0"]

eqZeroArgs :: [Op]
eqZeroArgs = [OLLoad 2, OLdcLong 0, OLCmp, OIfeq "case_taken_1"]

tailCode :: [Op]
tailCode = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

expectedCode :: [Op]
expectedCode =
  [OLabel "entry" [0, 1]] ++ bankReads ++ ltWordArgs
  ++ [OLLoad 2, OLLoad 4, OLMul, OLStore 6, OGoto "case_join_0"
     ,OLabel "case_taken_0" [0, 1, 2, 4]]
  ++ eqZeroArgs
  ++ [OLLoad 2, OLLoad 4, OLSub, OLStore 6, OGoto "case_join_1"
     ,OLabel "case_taken_1" [0, 1, 2, 4]]
  ++ [OLLoad 2, OLLoad 4, OLAdd, OLStore 6
     ,OLabel "case_join_1" [0, 1, 2, 4, 6]
     ,OLabel "case_join_0" [0, 1, 2, 4, 6]]
  ++ tailCode

inputs :: [(Word64, Word64)]
inputs =
  [ (0, 0), (0, 1), (1, 0), (1, 2), (2, 1)
  , (9223372036854775807, 9223372036854775808)
  , (9223372036854775808, 9223372036854775807)
  , (9223372036854775808, 9223372036854775808)
  , (maxBound, 1), (1, maxBound), (maxBound, maxBound)
  , (maxBound - 1, maxBound)
  ]

-- | Total: strict canonical unsigned-decimal parse for the Word64 model
-- oracle. Admits exactly the canonical vocabulary the projector accepts
-- ("0" or a leading nonzero ASCII digit, at most 20 chars, value at most
-- 2^64-1); every wider legacy spelling fails closed to Nothing.
wordLiteralValue :: String -> Maybe Word64
wordLiteralValue digits
  | length digits > 20 = Nothing
  | not (canonical digits) = Nothing
  | number > 18446744073709551615 = Nothing
  | otherwise = Just (fromInteger number)
  where
    canonical :: String -> Bool
    canonical "0" = True
    canonical (lead : rest) = lead >= '1' && lead <= '9'
      && all (\c -> c >= '0' && c <= '9') rest
    canonical [] = False
    number = decimalValue digits
    decimalValue :: String -> Integer
    decimalValue = go 0
      where
        go :: Integer -> String -> Integer
        go n [] = n
        go n (c : rest) =
          let n' = n * 10 + toInteger (fromEnum c - fromEnum '0') in n' `seq` go n' rest

sourceResult :: AstExpr -> Word64 -> Word64 -> Maybe Word64
sourceResult expression x y = eval expression
  where
    argument (AstVar identity)
      | identity == first = Just x
      | identity == second = Just y
    argument (AstLitArg (NumberLiteral "word" digits)) = wordLiteralValue digits
    argument _ = Nothing
    comparisonResult name [left, right] = do
      a <- argument left
      b <- argument right
      case name of
        "ltWord#" -> Just (a < b)
        "eqWord#" -> Just (a == b)
        _ -> Nothing
    comparisonResult _ _ = Nothing
    eval (AstCase (AstOp (PrimOp name) args [AstRep "int"] Nothing) _ _ alts) = do
      result <- comparisonResult name args
      let matches = [(con == LitAlt (NumberLiteral "int" "1"), rhs)
                     | AstAlt con [] rhs <- alts,
                       con == LitAlt (NumberLiteral "int" "1") || con == DefaultAlt]
          selected = [rhs | (isOne, rhs) <- matches,
                        (result && isOne) || (not result && not isOne)]
      case selected of
        [rhs] -> eval rhs
        _ -> Nothing
    eval (AstOp (PrimOp name) args [AstRep "word"] Nothing) = do
      values <- case args of
        [left, right] -> (,) <$> argument left <*> argument right
        _ -> Nothing
      case (name, values) of
        ("plusWord#", (left, right)) -> Just (left + right)
        ("minusWord#", (left, right)) -> Just (left - right)
        ("timesWord#", (left, right)) -> Just (left * right)
        _ -> Nothing
    eval _ = Nothing

data Value = FiberValue | BankValue | Small Integer | Wide Int64 deriving (Eq, Show)

physicalResult :: Plan -> Word64 -> Word64 -> Either String Word64
physicalResult plan x y = fst <$> go (length code + 1) 0 [] [] (x, y)
  where
    code = pCode plan
    toLong :: Integer -> Int64
    toLong = fromIntegral . (fromInteger :: Integer -> Word64)
    go :: Int -> Int -> [Value] -> [(Int, Int64)] -> (Word64, Word64)
      -> Either String (Word64, Word64)
    go fuel pc stack locals bank
      | fuel <= 0 = Left "physical instruction bound"
      | otherwise = case (drop pc code, stack) of
          (OLabel _ initialized : _, [])
            | initialized == sort (0 : 1 : map fst locals) -> next [] locals bank
          (OALoad 1 : _, _) -> next (FiberValue : stack) locals bank
          (OGetField : _, FiberValue : rest) -> next (BankValue : rest) locals bank
          (OLdcInt value : _, _) -> next (Small value : stack) locals bank
          (OLdcLong value : _, _) -> next (Wide (toLong value) : stack) locals bank
          (OLALoad : _, Small 0 : BankValue : rest) -> next (Wide (fromIntegral (fst bank)) : rest) locals bank
          (OLALoad : _, Small 1 : BankValue : rest) -> next (Wide (fromIntegral (snd bank)) : rest) locals bank
          (OLLoad slot : _, _) -> case lookup slot locals of
            Just value -> next (Wide value : stack) locals bank
            Nothing -> Left "uninitialized physical local"
          (OLStore slot : _, Wide value : rest) ->
            next rest ((slot, value) : filter ((/= slot) . fst) locals) bank
          (OLAdd : _, Wide right : Wide left : rest) -> next (Wide (left + right) : rest) locals bank
          (OLSub : _, Wide right : Wide left : rest) -> next (Wide (left - right) : rest) locals bank
          (OLMul : _, Wide right : Wide left : rest) -> next (Wide (left * right) : rest) locals bank
          (OLXor : _, Wide right : Wide left : rest) -> next (Wide (left `xor` right) : rest) locals bank
          (OLCmp : _, Wide right : Wide left : rest) ->
            next (Small (if left < right then -1 else if left > right then 1 else 0) : rest) locals bank
          (OIfeq target : _, Small value : rest) ->
            if value == 0 then jump target rest else next rest locals bank
          (OIflt target : _, Small value : rest) ->
            if value < 0 then jump target rest else next rest locals bank
          (OGoto target : _, _) -> jump target stack
          (OLAStore : _, Wide value : Small 0 : BankValue : rest) ->
            next rest locals (fromIntegral value, snd bank)
          (OIReturn : _, [Small 2]) | pc == length code - 1 -> Right bank
          _ -> Left "malformed physical Word# block"
      where
        next = go (fuel - 1) (pc + 1)
        jump target rest = case findIndex (isLabel target) code of
          Just destination | destination > pc -> go (fuel - 1) destination rest locals bank
          _ -> Left "non-forward or missing physical target"
    isLabel target (OLabel label _) = target == label
    isLabel _ _ = False

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact Word# v1 case-tree code", accepted base (\plan -> pCode plan == expectedCode))
  , ("plan limits, slots, admission and roundtrip", accepted base (\plan ->
      length (pCode plan) == 48 && length [() | OLabel _ _ <- pCode plan] == 5
      && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
      && pReserved plan == exactReserved && pWorker plan == WorkerIdent "main" "Main" "rawNestedWord" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7" && pDocHash plan == docHash
      && pSrcHash plan == sourceHash
      && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11
      && roundTrip plan))
  , ("source model agrees with physical unsigned comparison and wrap", accepted base (\plan ->
      all (\(x, y) -> sourceResult baseBody x y == either (const Nothing) Just (physicalResult plan x y)) inputs))
  , ("reversed alternative order preserves source semantics", accepted (document (reverseTree baseBody)) (\plan ->
      case project base of Right original -> pCode plan == pCode original; Left _ -> False))
  , ("word literal arithmetic endpoints are admitted", accepted (document withWordLiteral) (\plan ->
      OLdcLong (-1) `elem` pCode plan && roundTrip plan))
  ]
  where
    reverseTree (AstCase scrut binder altType alts) =
      AstCase scrut binder altType (reverse alts)
    reverseTree expression = expression
    withWordLiteral = replaceTimesLeaf baseBody
    replaceTimesLeaf (AstCase scrut binder altType alts) = AstCase scrut binder altType
      [AstAlt con binders (replaceTimesLeaf rhs) | AstAlt con binders rhs <- alts]
    replaceTimesLeaf (AstOp (PrimOp "timesWord#") [left, _] reps tycon) =
      AstOp (PrimOp "timesWord#")
        [left, AstLitArg (NumberLiteral "word" "18446744073709551615")] reps tycon
    replaceTimesLeaf expression = expression

negativeChecks :: [(String, Bool)]
negativeChecks =
  [ ("case tree must nest", refused (project (document (wordOp "plusWord#" [var first, var second]))))
  , ("case identity collides with formal", refused (project (document (caseNode first "ltWord#"
      [var first, var second] (wordOp "plusWord#" [var first, var second])
      (caseNode innerId "eqWord#" [var first, wordArg]
        (wordOp "plusWord#" [var first, var second]) (wordOp "minusWord#" [var first, var second]))))))
  , ("duplicate nested case identity", refused (project (document (caseNode outerId "ltWord#"
      [var first, var second]
      (caseNode outerId "eqWord#" [var first, wordArg]
        (wordOp "plusWord#" [var first, var second]) (wordOp "minusWord#" [var first, var second]))
      (wordOp "timesWord#" [var first, var second])))))
  , ("unsupported operation", refused (project (document (caseNode outerId "gtWord#"
      [var first, var second] baseBody (wordOp "timesWord#" [var first, var second])))))
  , ("case alternative binder", refused (project (document (addAltBinder baseBody))))
  , ("case alt tag", refused (project (document (replaceOneTag baseBody))))
  , ("case alt type", refused (project (document (replaceAltType baseBody))))
  , ("case label cap", refused (project (document (chain 8))))
  , ("word literal overflow", refused (project (document (replaceLeafLiteral "18446744073709551616"))))
  , ("noncanonical word literal", refused (project (document (replaceLeafLiteral "00"))))
  , ("top namespace parent", refused (project (mapTopIdentity (\ident -> ident {identParent = Just "field"}) base)))
  , ("misordered banks", refused (mapMethod (\spec -> spec {msBankX = 1})))
  , ("v1 gate refuses the XOR plan", gateRefused)
  ]
  where
    addAltBinder (AstCase scrut binder altType (AstAlt con [] yes : rest)) =
      AstCase scrut binder altType (AstAlt con [AstBinder (local "ghost" 9) [AstRep "int"] Nothing] yes : rest)
    addAltBinder expression = expression
    replaceOneTag (AstCase scrut binder altType (AstAlt (LitAlt _) binders yes : rest)) =
      AstCase scrut binder altType (AstAlt (LitAlt (NumberLiteral "int" "2")) binders yes : rest)
    replaceOneTag expression = expression
    replaceAltType (AstCase scrut binder _ alts) = AstCase scrut binder (PrimAlt (AstRep "word")) alts
    replaceAltType expression = expression
    replaceLeafLiteral value = replaceTimesLeafWith value baseBody
    replaceTimesLeafWith value (AstCase scrut binder altType alts) =
      AstCase scrut binder altType
        [AstAlt con binders (replaceTimesLeafWith value rhs) | AstAlt con binders rhs <- alts]
    replaceTimesLeafWith value (AstOp (PrimOp "timesWord#") [left, _] reps tycon) =
      AstOp (PrimOp "timesWord#")
        [left, AstLitArg (NumberLiteral "word" value)] reps tycon
    replaceTimesLeafWith _ expression = expression
    gateRefused = case project base of
      Left _ -> False
      Right plan -> isLeft (validatePlan
        (plan {pAdmission = (pAdmission plan) {aGate = planGate}}))
    chain :: Int -> AstExpr
    chain count = go 0 count
    go :: Int -> Int -> AstExpr
    go _ 0 = wordOp "plusWord#" [var first, var second]
    go index remaining = caseNode (local ("case" ++ show index) (toInteger index + 2))
      "ltWord#" [var first, var second]
      (go (index + 1) (remaining - 1)) (wordOp "minusWord#" [var first, var second])

mapTopIdentity :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
mapTopIdentity change doc = doc {astItems = map update (astItems doc)}
  where
    update (AstBindGroup recursive binds) = AstBindGroup recursive
      [AstBind (binder {binderIdent = change (binderIdent binder)}) rhs | AstBind binder rhs <- binds]
    update item = item

mapMethod :: (MethodSpec -> MethodSpec) -> Either String Plan
mapMethod change = projectWordCaseTreePlan wanted (change method) docHash sourceHash base

main :: IO ()
main = do
  let failures = [name | (name, passed) <- positiveChecks ++ negativeChecks, not passed]
  unless (null failures) $ do
    mapM_ (hPutStrLn stderr . ("FAILED: " ++)) failures
    exitFailure
  case project base of
    Left reason -> hPutStrLn stderr ("base project refused: " ++ reason) >> exitFailure
    Right plan -> unless (roundTrip plan && validatePlan plan == Right () && not (isLeft (project base)) ) exitFailure
