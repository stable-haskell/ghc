-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure source/physical-model checks, not native or JSTG admission oracles.
-- These public typed constructors are intentional synthetic inputs, including
-- partial headers and malformed values; they have no FullValidation standing.
-- Strict compilation, this checker and the original fixture are UNRUN until
-- an admitted window. Existing independent native expectations stay untouched.
-- Comparisons/case binders carry int; operands/arithmetic/results carry int64.
-- Build with -Wall -Werror -hide-all-packages -package base, and -i paths for
-- this directory, plan-model, jstg-ast, jstg-reader, jstg-lowerer and
-- worker-encoder. No frontend is needed for the pure Check; the original
-- fixture needs fresh GHC -O1/JAR acceptance.
module Main (main) where

import Data.Either (isLeft)
import Data.Int (Int64)
import Data.List (findIndex, isInfixOf, sort)
import Data.Word (Word64)
import Int64CaseTree (projectInt64CaseTreePlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawNested64" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
first, second, topID :: AstIdent
first = local "x" 0
second = local "y" 1
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawNested64" Nothing Nothing
int64Binder :: AstIdent -> AstBinder
int64Binder identity = AstBinder identity [AstRep "int64"] Nothing
caseBinder :: AstIdent -> AstBinder
caseBinder identity = AstBinder identity [AstRep "int"] Nothing
left, right :: AstArg
left = AstVar first
right = AstVar second
literal :: String -> AstArg
literal = AstLitArg . NumberLiteral "int64"
binary :: String -> AstArg -> AstArg -> AstExpr
binary name a b = AstOp (PrimOp name) [a, b] [AstRep "int64"] Nothing
comparison :: String -> AstArg -> AstArg -> AstExpr
comparison name a b = AstOp (PrimOp name) [a, b] [AstRep "int"] Nothing
node :: AstIdent -> String -> AstArg -> AstArg -> AstExpr -> AstExpr -> AstExpr
node identity name a b yes no = AstCase (comparison name a b) (caseBinder identity) (PrimAlt (AstRep "int"))
  [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no]

tree :: String -> String -> String -> String -> String -> AstExpr
tree outer inner a b c = node (local "case" 0) outer left right
  (binary a left right)
  (node (local "case" 1) inner left right (binary b left right) (binary c left right))
baseBody :: AstExpr
baseBody = tree "ltInt64#" "eqInt64#" "subInt64#" "plusInt64#" "timesInt64#"

document :: AstExpr -> AstDoc
document body = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [int64Binder first, int64Binder second] body (Just [AstRep "int64"]) Nothing)]] [] [] []
base :: AstDoc
base = document baseBody
project :: AstDoc -> Either String Plan
project = projectInt64CaseTreePlan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc check = case project doc of
  Right plan -> validatePlan plan == Right () && check plan
  Left _ -> False
refused :: Either String a -> Bool
refused (Left reason) = not (null reason)
refused (Right _) = False
refusedBecause :: String -> Either String a -> Bool
refusedBecause fragment (Left reason) = fragment `isInfixOf` reason
refusedBecause _ (Right _) = False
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
    item item0 = item0
withTopID :: (AstIdent -> AstIdent) -> AstDoc
withTopID change = mapTop (\b -> b {binderIdent = change (binderIdent b)}) base
withFirst :: (AstBinder -> AstBinder) -> AstDoc
withFirst change = mapRhs rhs base
  where
    rhs (AstClosure update ccs free (a : rest) body reps deadEnd) =
      AstClosure update ccs free (change a : rest) body reps deadEnd
    rhs other = other
closureDoc :: String -> String -> [AstIdent] -> [AstBinder] -> Maybe [AstRep] -> Maybe Bool -> AstDoc
closureDoc update ccs free args reps deadEnd =
  mapRhs (const (AstClosure update ccs free args baseBody reps deadEnd)) base
root :: (AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> AstExpr) -> AstDoc
root change = case baseBody of
  AstCase scrut b kind alts -> document (change scrut b kind alts)
  other -> document other
mapArgs :: (AstArg -> AstArg) -> AstExpr -> AstExpr
mapArgs change (AstOp op args reps tycon) = AstOp op (map change args) reps tycon
mapArgs change (AstCase scrut b kind alts) = AstCase (mapArgs change scrut) b kind
  [AstAlt con binders (mapArgs change body) | AstAlt con binders body <- alts]
mapArgs _ other = other

expectedCode :: [Op]
expectedCode =
  [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
   OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4,
   OLLoad 2, OLLoad 4, OLCmp, OIflt "case_taken_0",
   OLLoad 2, OLLoad 4, OLCmp, OIfeq "case_taken_1",
   OLLoad 2, OLLoad 4, OLMul, OLStore 6, OGoto "case_join_1",
   OLabel "case_taken_1" [0,1,2,4], OLLoad 2, OLLoad 4, OLAdd, OLStore 6,
   OLabel "case_join_1" [0,1,2,4,6], OGoto "case_join_0",
   OLabel "case_taken_0" [0,1,2,4], OLLoad 2, OLLoad 4, OLSub, OLStore 6,
   OLabel "case_join_0" [0,1,2,4,6],
   OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

arithmeticNames, comparisonNames :: [String]
arithmeticNames = ["plusInt64#", "subInt64#", "timesInt64#"]
comparisonNames = ["ltInt64#", "eqInt64#"]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("tree shape and roundtrip " ++ show (outer, inner, a, b, c),
      accepted (document (tree outer inner a b c)) (\plan -> length (pCode plan) == 44
        && length [() | OLabel _ _ <- pCode plan] == 5 && roundTrip plan))
  | outer <- comparisonNames, inner <- comparisonNames,
    a <- arithmeticNames, b <- arithmeticNames, c <- arithmeticNames]
  ++ [("exact physical nested code", accepted base (\plan -> pCode plan == expectedCode))
     ,("slots/banks/reserved/RETURN2", accepted base (\plan -> pSlots plan ==
         [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong] && pReserved plan == exactReserved
         && length [() | OIReturn <- pCode plan] == 1))
     ,("bound worker method hashes gate", accepted base (\plan -> pWorker plan == WorkerIdent "main" "Main" "rawNested64" "v"
         && pMethod plan == MethodRef "hs/main/Main" "b7" && pDocHash plan == docHash && pSrcHash plan == sourceHash
         && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("reversed alternative order", accepted (root (\s b t alts -> AstCase s b t (reverse alts))) roundTrip)
     ,("global top ordinal zero retained selection", accepted (withTopID (\i -> i {identOrdinal = Just 0})) roundTrip)
     ,("uppercase hashes unchanged contract", case projectInt64CaseTreePlan wanted method
         (replicate 64 'A') (replicate 64 'B') base of Right plan -> roundTrip plan; Left _ -> False)
     ,("case tree in both arms", accepted (document bothArms) (\plan -> length (pCode plan) == 55 && roundTrip plan))
     ,("three comparisons fit", accepted (document (chain 3)) (\plan -> length (pCode plan) == 55 && roundTrip plan))]
  ++ [("canonical maximum method label", case projectInt64CaseTreePlan wanted
         (method {msName="b2147483647"}) docHash sourceHash base of
         Right plan -> roundTrip plan; Left _ -> False)
     ,("case local maximum ordinal", accepted
         (root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Just 2147483647}}) t a)) roundTrip)]
  ++ [("canonical literal " ++ value, accepted
      (document (mapArgs (\arg -> if arg == right then literal value else arg) baseBody)) roundTrip)
     | value <- ["0", "-1", "9223372036854775807", "-9223372036854775808"]]
  where
    bothArms = node (local "case" 0) "ltInt64#" left right
      (node (local "case" 1) "eqInt64#" left (literal "0") (binary "plusInt64#" left right) (binary "subInt64#" left right))
      (node (local "case" 2) "ltInt64#" right (literal "0") (binary "timesInt64#" left right) (binary "subInt64#" right left))

chain :: Int -> AstExpr
chain = go 0
  where
    go :: Integer -> Int -> AstExpr
    go _ 0 = binary "plusInt64#" left right
    go index count = node (local "case" index) "ltInt64#" left right
      (go (index + 1) (count - 1)) (binary "subInt64#" right left)

-- Independent source-shaped Integer formulas with explicit signed64 wrapping,
-- distinct from the physical Int64 stack/label execution below. This is a
-- pure model check, never a replacement for the independent native oracle.
sourceResult :: AstExpr -> Int64 -> Int64 -> Maybe Int64
sourceResult body x y = fromInteger <$> eval (16 :: Int) body
  where
    wrap n = (n + 9223372036854775808) `mod` 18446744073709551616 - 9223372036854775808
    arg (AstVar identity) | identity == first = Just (toInteger x)
                         | identity == second = Just (toInteger y)
    arg (AstLitArg (NumberLiteral "int64" value)) = case reads value :: [(Integer, String)] of
      [(n, "")] -> Just (wrap n)
      _ -> Nothing
    arg _ = Nothing
    eval fuel _ | fuel <= 0 = Nothing
    eval _ (AstOp (PrimOp name) [a,b] reps Nothing) = do
      l <- arg a
      r <- arg b
      case (name, reps) of
        ("plusInt64#", [AstRep "int64"]) -> Just (wrap (l + r))
        ("subInt64#", [AstRep "int64"]) -> Just (wrap (l - r))
        ("timesInt64#", [AstRep "int64"]) -> Just (wrap (l * r))
        ("ltInt64#", [AstRep "int"]) -> Just (if l < r then 1 else 0)
        ("eqInt64#", [AstRep "int"]) -> Just (if l == r then 1 else 0)
        _ -> Nothing
    eval fuel (AstCase scrut _ _ alts) = do
      result <- eval (fuel - 1) scrut
      case [rhs | AstAlt (LitAlt (NumberLiteral "int" "1")) [] rhs <- alts, result == 1] of
        [yes] -> eval (fuel - 1) yes
        [] -> case [rhs | AstAlt DefaultAlt [] rhs <- alts] of
          [no] -> eval (fuel - 1) no
          _ -> Nothing
        _ -> Nothing
    eval _ _ = Nothing

data Value = FiberValue | BankValue | Small Integer | Wide Int64 deriving (Eq, Show)
runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan = runPlanWith compare

runPlanWith :: (Int64 -> Int64 -> Ordering) -> Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlanWith compareValues plan x y = go (length code + 1) 0 [] [] (x, y)
  where
    code = pCode plan
    go :: Int -> Int -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go fuel pc stack locals bank
      | fuel <= 0 = Left "physical instruction bound"
      | otherwise = case (drop pc code, stack) of
          (OLabel _ initialized : _, []) | initialized == sort (0 : 1 : map fst locals) -> next [] locals bank
          (OALoad 1 : _, _) -> next (FiberValue : stack) locals bank
          (OGetField : _, FiberValue : rest) -> next (BankValue : rest) locals bank
          (OLdcInt n : _, _) -> next (Small n : stack) locals bank
          (OLdcLong n : _, _) -> next (Wide (fromInteger n) : stack) locals bank
          (OLALoad : _, Small 0 : BankValue : rest) -> next (Wide (fst bank) : rest) locals bank
          (OLALoad : _, Small 1 : BankValue : rest) -> next (Wide (snd bank) : rest) locals bank
          (OLLoad slot : _, _) -> case lookup slot locals of
            Just n -> next (Wide n : stack) locals bank
            Nothing -> Left "uninitialized physical local"
          (OLStore slot : _, Wide n : rest) -> next rest ((slot,n) : filter ((/= slot) . fst) locals) bank
          (OLAdd : _, Wide r : Wide l : rest) -> next (Wide (l + r) : rest) locals bank
          (OLSub : _, Wide r : Wide l : rest) -> next (Wide (l - r) : rest) locals bank
          (OLMul : _, Wide r : Wide l : rest) -> next (Wide (l * r) : rest) locals bank
          (OLCmp : _, Wide r : Wide l : rest) ->
            let result = case compareValues l r of LT -> -1; EQ -> 0; GT -> 1
            in next (Small result : rest) locals bank
          (OIfeq target : _, Small n : rest) -> if n == 0 then jump target rest else next rest locals bank
          (OIflt target : _, Small n : rest) -> if n < 0 then jump target rest else next rest locals bank
          (OGoto target : _, _) -> jump target stack
          (OLAStore : _, Wide n : Small 0 : BankValue : rest) -> next rest locals (n, snd bank)
          (OIReturn : _, [Small 2]) | pc == length code - 1 -> Right bank
          _ -> Left "malformed physical block"
      where
        next = go (fuel - 1) (pc + 1)
        jump target rest = case findIndex (label target) code of
          Just destination | destination > pc -> go (fuel - 1) destination rest locals bank
          _ -> Left "non-forward or missing physical target"
    label target (OLabel name _) = target == name
    label _ _ = False

inputs :: [(Int64, Int64)]
inputs = [(0,0),(7,2),(2,7),(-3,5),(5,-3),(-1,-1),
          (minBound,maxBound),(maxBound,minBound),(minBound,minBound),(maxBound,maxBound),
          (minBound,-1),(-1,minBound),(0,1),(0,-1)]
modelChecks :: [(String, Bool)]
modelChecks =
  [("physical/reference " ++ show (outer, inner, a, b, c, x, y),
      let body = tree outer inner a b c in accepted (document body) (\plan ->
        case sourceResult body x y of Just expected -> runPlan plan x y == Right (expected,y); Nothing -> False))
  | outer <- comparisonNames, inner <- comparisonNames,
    a <- arithmeticNames, b <- arithmeticNames, c <- arithmeticNames, (x,y) <- inputs]
  ++ [("model sees inverted root branch", accepted base (\plan -> runPlan (plan {pCode = map invert (pCode plan)}) 2 7 /= runPlan plan 2 7))
     ,("model sees reversed operand order", accepted base (\plan -> runPlan (plan {pCode = map swap (pCode plan)}) 2 7 /= runPlan plan 2 7))
     ,("model sees unsigned comparison", accepted base (\plan ->
         runPlanWith unsignedCompare plan minBound maxBound /= runPlan plan minBound maxBound))
     ,("model sees inverted equality branch", accepted base (\plan ->
         runPlan (plan {pCode=map invertEquality (pCode plan)}) 7 7 /= runPlan plan 7 7))
     ,("model sees wrong arithmetic leaf", accepted base (\plan ->
         runPlan (plan {pCode=map wrongLeaf (pCode plan)}) 2 7 /= runPlan plan 2 7))]
  ++ [("literal physical/reference " ++ show (value,x,y),
       let body = mapArgs (\a -> if a==right then literal value else a) baseBody
       in accepted (document body) (\plan -> case sourceResult body x y of
            Just expected -> runPlan plan x y == Right (expected,y); Nothing -> False))
     | value <- ["0","-1","9223372036854775807","-9223372036854775808"], (x,y) <- inputs]
  where
    invert (OIflt label) = OIfeq label
    invert op = op
    swap (OLLoad 2) = OLLoad 4
    swap (OLLoad 4) = OLLoad 2
    swap op = op
    unsignedCompare l r = compare (fromIntegral l :: Word64) (fromIntegral r :: Word64)
    invertEquality (OIfeq label) = OIflt label
    invertEquality op = op
    wrongLeaf OLSub = OLAdd
    wrongLeaf op = op

negativeChecks :: [(String, Bool)]
negativeChecks = [("source refusal " ++ name, refused (project doc)) | (name,doc) <-
  [("missing worker", base {astItems=[]})
  ,("selected string", base {astItems=[AstString (AstBinder topID [AstRep "addr"] (Just False)) "00"]})
  ,("selected string ghost", base {astItems=astItems base ++ [AstString (AstBinder topID [] Nothing) ""]})
  ,("duplicate selected identity", base {astItems=astItems base ++ astItems base})
  ,("same four fields different ord", base {astItems=astItems base ++ astItems (withTopID (\i -> i {identOrdinal=Just 1}))})
  ,("empty group", base {astItems=[AstBindGroup True []]})
  ,("bad nonrecursive group", base {astItems=[AstBindGroup False [topBinding,topBinding]]})
  ,("wrong version", base {astVersion="2.1-draft"}), ("empty module", base {astModule=""})
  ,("top entity", withTopID (\i -> i {identEntity=ConstructorEntity}))
  ,("top namespace", withTopID (\i -> i {identNamespace="f",identParent=Just "F"}))
  ,("top parent", withTopID (\i -> i {identParent=Just "F"}))
  ,("top local", withTopID (\i -> i {identUnit=Nothing,identModule=Nothing,identOrdinal=Just 0}))
  ,("top ordinal", withTopID (\i -> i {identOrdinal=Just (-1)}))
  ,("top reps", mapTop (\b -> b {binderReps=[AstRep "int"]}) base)
  ,("top exported absent", mapTop (\b -> b {binderExported=Nothing}) base)
  ,("first reps", withFirst (\b -> b {binderReps=[AstRep "word"]}))
  ,("machine int formal", withFirst (\b -> b {binderReps=[AstRep "int"]}))
  ,("unsigned word64 formal", withFirst (\b -> b {binderReps=[AstRep "word64"]}))
  ,("first exported", withFirst (\b -> b {binderExported=Just False}))
  ,("first entity", withFirst (\b -> b {binderIdent=first {identEntity=TyconEntity}}))
  ,("first namespace", withFirst (\b -> b {binderIdent=first {identNamespace="f",identParent=Just "F"}}))
  ,("first parent", withFirst (\b -> b {binderIdent=first {identParent=Just "F"}}))
  ,("first qualified", withFirst (\b -> b {binderIdent=first {identUnit=Just "main",identModule=Just "Main"}}))
  ,("first ord absent", withFirst (\b -> b {binderIdent=first {identOrdinal=Nothing}}))
  ,("first ord too large", withFirst (\b -> b {binderIdent=first {identOrdinal=Just 2147483648}}))
  ,("first empty name", withFirst (\b -> b {binderIdent=first {identName=""}}))
  ,("capture", closureDoc "reentrant" "current" [first] [int64Binder first,int64Binder second] (Just [AstRep "int64"]) Nothing)
  ,("update", closureDoc "updatable" "current" [] [int64Binder first,int64Binder second] (Just [AstRep "int64"]) Nothing)
  ,("unknown ccs", closureDoc "reentrant" "unknown" [] [int64Binder first,int64Binder second] (Just [AstRep "int64"]) Nothing)
  ,("wrong result reps", closureDoc "reentrant" "current" [] [int64Binder first,int64Binder second] (Just [AstRep "word"]) Nothing)
  ,("machine int closure result", closureDoc "reentrant" "current" [] [int64Binder first,int64Binder second] (Just [AstRep "int"]) Nothing)
  ,("absent result reps", closureDoc "reentrant" "current" [] [int64Binder first,int64Binder second] Nothing Nothing)
  ,("dead end", closureDoc "reentrant" "current" [] [int64Binder first,int64Binder second] (Just [AstRep "int64"]) (Just True))
  ,("dead end false", closureDoc "reentrant" "current" [] [int64Binder first,int64Binder second] (Just [AstRep "int64"]) (Just False))
  ,("one formal", closureDoc "reentrant" "current" [] [int64Binder first] (Just [AstRep "int64"]) Nothing)
  ,("duplicate formals", closureDoc "reentrant" "current" [] [int64Binder first,int64Binder first] (Just [AstRep "int64"]) Nothing)
  ,("no nested case", document (node (local "case" 0) "ltInt64#" left right (binary "plusInt64#" left right) (binary "subInt64#" left right)))
  ,("direct leaf", document (binary "plusInt64#" left right))
  ,("wrong comparison", root (\_ b t a -> AstCase (comparison "gtInt64#" left right) b t a))
  ,("arithmetic scrutinee", root (\_ b t a -> AstCase (binary "plusInt64#" left right) b t a))
  ,("wrong alt type", root (\s b _ a -> AstCase s b PolyAlt a))
  ,("case binder collides formal", root (\s _ t a -> AstCase s (caseBinder first) t a))
  ,("case binder collides nested", root (\s _ t a -> AstCase s (caseBinder (local "case" 1)) t a))
  ,("case binder reps", root (\s b t a -> AstCase s (b {binderReps=[]}) t a))
  ,("int64 case binder reps", root (\s b t a -> AstCase s (b {binderReps=[AstRep "int64"]}) t a))
  ,("case binder exported", root (\s b t a -> AstCase s (b {binderExported=Just False}) t a))
  ,("case binder entity", root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identEntity=TyconEntity}}) t a))
  ,("case binder qualified", root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identUnit=Just "main",identModule=Just "Main"}}) t a))
  ,("case binder ordinal absent", root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Nothing}}) t a))
  ,("case binder ordinal negative", root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Just (-1)}}) t a))
  ,("case binder ordinal huge", root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Just 2147483648}}) t a))
  ,("case binder parent", root (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identParent=Just "F"}}) t a))
  ,("missing alt", root (\s b t _ -> AstCase s b t []))
  ,("duplicate DEFAULT", root (\s b t _ -> AstCase s b t (replicate 2 (AstAlt DefaultAlt [] (binary "plusInt64#" left right)))))
  ,("alt binders", root (\s b t _ -> AstCase s b t
      [AstAlt (LitAlt (NumberLiteral "int" "1")) [int64Binder (local "z" 0)] baseBody,
       AstAlt DefaultAlt [] (binary "plusInt64#" left right)]))
  ,("literal zero alt", root (\s b t _ -> AstCase s b t
      [AstAlt (LitAlt (NumberLiteral "int" "0")) [] baseBody, AstAlt DefaultAlt [] (binary "plusInt64#" left right)]))
  ,("int64 alt literal", root (\s b t _ -> AstCase s b t
      [AstAlt (LitAlt (NumberLiteral "int64" "1")) [] baseBody, AstAlt DefaultAlt [] (binary "plusInt64#" left right)]))
  ,("comparison result_tycon", root (\_ b t a -> AstCase
      (AstOp (PrimOp "ltInt64#") [left,right] [AstRep "int"] (Just topID)) b t a))
  ,("comparison wrong reps", root (\_ b t a -> AstCase
      (AstOp (PrimOp "ltInt64#") [left,right] [AstRep "word"] Nothing) b t a))
  ,("comparison int64 result", root (\_ b t a -> AstCase
      (AstOp (PrimOp "ltInt64#") [left,right] [AstRep "int64"] Nothing) b t a))
  ,("machine comparison name", root (\_ b t a -> AstCase (comparison "<#" left right) b t a))
  ,("sibling case collision", document (node (local "case" 0) "ltInt64#" left right
      (node (local "case" 1) "ltInt64#" left right (binary "plusInt64#" left right) (binary "subInt64#" left right))
      (node (local "case" 1) "eqInt64#" left right (binary "plusInt64#" left right) (binary "timesInt64#" left right))))
  ,("case-variable use", document (mapArgs (\a -> if a==left then AstVar (local "case" 0) else a) baseBody))
  ,("out of scope var", document (mapArgs (\a -> if a==left then AstVar (local "other" 0) else a) baseBody))
  ,("same name different ord", document (mapArgs (\a -> if a==left then AstVar (first {identOrdinal=Just 1}) else a) baseBody))
  ,("constructor rhs", mapRhs (const (AstConRhs "current" constructorID [left,right] Nothing)) base)
  ,("app", document (AstApp topID [])), ("let", document (AstLet False [] baseBody))
  ,("LNE", document (AstLetNoEscape False [] baseBody)), ("tick", document (AstTick "source" baseBody))
  ,("constructor leaf", replaceLeaf (AstCon constructorID [left,right] [[AstRep "int64"]]))
  ,("literal-only leaf", replaceLeaf (AstLit (NumberLiteral "int64" "1")))
  ,("foreign leaf", replaceLeaf (AstOp (ForeignDynamic "ccall" "safe") [left,right] [AstRep "int64"] Nothing))
  ,("primitive call leaf", replaceLeaf (AstOp (PrimCall "f" "main") [left,right] [AstRep "int64"] Nothing))
  ,("wrong leaf op", replaceLeaf (binary "quotInt64#" left right))
  ,("wrong op reps", replaceLeaf (AstOp (PrimOp "plusInt64#") [left,right] [AstRep "word"] Nothing))
  ,("machine arithmetic result", replaceLeaf (AstOp (PrimOp "plusInt64#") [left,right] [AstRep "int"] Nothing))
  ,("machine arithmetic name", replaceLeaf (binary "+#" left right))
  ,("wrong result_tycon", replaceLeaf (AstOp (PrimOp "plusInt64#") [left,right] [AstRep "int64"] (Just topID)))
  ,("wrong arity", replaceLeaf (AstOp (PrimOp "plusInt64#") [left] [AstRep "int64"] Nothing))
  ,("instruction cap", document (chain 4)), ("label traversal cap", document (chain 8))
  ,("selection cap", base {astItems=replicate 65538 (AstString (AstBinder otherID [] (Just False)) "")})]]
  ++ [("literal refusal " ++ value, refused (project (document
      (mapArgs (\a -> if a==left then literal value else a) baseBody))))
     | value <- ["", "-0", "+1", "01", "1.0", "1e0", " 1", "9223372036854775808", "-9223372036854775809", replicate 21 '1', "١"]]
  ++ [("literal rep refusal " ++ rep, refused (project (document
      (mapArgs (\a -> if a==right then AstLitArg (NumberLiteral rep "0") else a) baseBody))))
     | rep <- ["int","word64","word"]]
  ++ [("full operand identity refusal " ++ name, refused (project (document
      (mapArgs (\a -> if a==left then AstVar (change first) else a) baseBody))))
     | (name,change) <-
       [("entity", \i -> i {identEntity=ConstructorEntity})
       ,("namespace", \i -> i {identNamespace="f",identParent=Just "F"})
       ,("parent empty present", \i -> i {identParent=Just ""})
       ,("unit", \i -> i {identUnit=Just "main"})
       ,("module", \i -> i {identModule=Just "Main"})
       ,("ordinal absent", \i -> i {identOrdinal=Nothing})
       ,("ordinal", \i -> i {identOrdinal=Just 1})]]
  where
    topBinding = AstBind (AstBinder topID [AstRep "lifted"] (Just False))
      (AstClosure "reentrant" "current" [] [int64Binder first,int64Binder second] baseBody (Just [AstRep "int64"]) Nothing)
    otherID = topID {identName="other"}
    constructorID = AstIdent ConstructorEntity (Just "main") (Just "Main") "d" "Box" Nothing Nothing
    replaceLeaf expression = document (node (local "case" 0) "ltInt64#" left right
      (node (local "case" 1) "eqInt64#" left (literal "0") expression (binary "plusInt64#" left right)) (binary "timesInt64#" left right))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("parameter " ++ name, refused result) | (name,result) <-
    [("bank x", projectInt64CaseTreePlan wanted (method {msBankX=1}) docHash sourceHash base)
    ,("bank y", projectInt64CaseTreePlan wanted (method {msBankY=0}) docHash sourceHash base)
    ,("method leading zero", projectInt64CaseTreePlan wanted (method {msName="b01"}) docHash sourceHash base)
    ,("method huge", projectInt64CaseTreePlan wanted (method {msName="b2147483648"}) docHash sourceHash base)
    ,("method wrong owner", projectInt64CaseTreePlan wanted (method {msOwner="elsewhere"}) docHash sourceHash base)
    ,("method malformed", projectInt64CaseTreePlan wanted (method {msName="b-1"}) docHash sourceHash base)
    ,("wanted ns", projectInt64CaseTreePlan (wanted {wwNs="f"}) method docHash sourceHash base)
    ,("wrong wanted", projectInt64CaseTreePlan (wanted {wwModule="Other"}) method docHash sourceHash base)
    ,("doc hash", projectInt64CaseTreePlan wanted method (replicate 63 'a') sourceHash base)
    ,("source hash", projectInt64CaseTreePlan wanted method docHash (replicate 64 'z') base)]]

layoutChecks :: [(String, Bool)]
layoutChecks = [("layout refuses " ++ name, accepted base (\plan -> isLeft (validatePlan (change plan))))
  | (name,change) <-
    [("backward goto", \p -> p {pCode=map backward (pCode p)})
    ,("missing target", \p -> p {pCode=map missing (pCode p)})
    ,("uninitialized result", \p -> p {pCode=map early (pCode p)})
    ,("slot overlap", \p -> p {pSlots=SlotDecl 3 2 TyLong:pSlots p})
    ,("slot cap", \p -> p {pSlots=pSlots p ++ [SlotDecl 15 2 TyLong]})
    ,("wide upper load", \p -> p {pCode=map upper (pCode p)})
    ,("extra ops", \p -> p {pCode=pCode p ++ replicate 65 (OLdcInt 0)})
    ,("wrong gate", \p -> p {pAdmission=(pAdmission p) {aGate="unknown"}})]]
  where
    backward (OGoto _) = OGoto "entry"
    backward op = op
    missing (OIflt _) = OIflt "missing"
    missing op = op
    early (OLabel name initSlots) | name == "case_taken_0" = OLabel name (initSlots ++ [6])
    early op = op
    upper (OLLoad 2) = OLLoad 3
    upper op = op

resourceChecks :: [(String, Bool)]
resourceChecks =
  [("four cases hit instruction cap", refusedBecause "instruction cap" (project (document (chain 4))))
  ,("seven cases pass label guard before instruction cap", refusedBecause "instruction cap" (project (document (chain 7))))
  ,("eight cases hit label traversal cap", refusedBecause "label/traversal cap" (project (document (chain 8))))
  ,("selected worker at exact traversal budget", accepted atBudget roundTrip)
  ,("selected worker cannot hide exhausted traversal", refusedBecause "selection bound" (project overBudget))
  ,("sixteen labels fit Model", accepted base (\p -> validatePlan (extraLabels 11 p) == Right ()))
  ,("seventeen labels refuse Model", accepted base (\p -> refusedBecause "labels" (validatePlan (extraLabels 12 p))))
  ,("sixteen slots fit Model", accepted base (\p -> validatePlan (p {pSlots=pSlots p ++ [SlotDecl 14 2 TyLong]}) == Right ()))
  ]
  where
    filler = AstString (AstBinder (topID {identName="unselected"}) [] Nothing) ""
    atBudget = base {astItems=astItems base ++ replicate 65535 filler}
    overBudget = base {astItems=astItems base ++ replicate 65536 filler}
    extraLabels count plan = plan {pCode=case pCode plan of
      entry : rest -> entry : [OLabel ("unused_" ++ show n) [0,1] | n <- [1 .. count :: Int]] ++ rest
      [] -> []}

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ negativeChecks ++ parameterChecks ++ layoutChecks ++ resourceChecks
  outcomes <- mapM (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name) >> return ok) checks
  putStrLn (show (length (filter id outcomes)) ++ "/" ++ show (length checks) ++ " pure Int64# case-tree checks")
  if and outcomes then return () else exitFailure
