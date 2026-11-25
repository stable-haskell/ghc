-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure source/physical-model checks, not native or JSTG admission oracles.
-- These public typed constructors are intentional synthetic inputs, including
-- partial headers and malformed values; they have no FullValidation standing.
-- Strict compilation, this checker and the original fixtures are UNRUN until
-- an admitted window. Existing independent native expectations stay untouched.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.List (findIndex, sort)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import SizedIntCaseTree (projectSizedIntCaseTreePlan)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawNested" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

-- One row per family width: JSTG rep, primop suffix, v1.2 narrow shift count.
widths :: [(String, String, Integer)]
widths = [("int8", "Int8#", 56), ("int16", "Int16#", 48), ("int32", "Int32#", 32)]

suffixOf :: String -> String
suffixOf rep = case lookup rep [(r, s) | (r, s, _) <- widths] of
  Just suffix -> suffix
  Nothing -> error "unknown width rep"

narrowOf :: String -> Integer
narrowOf rep = case lookup rep [(r, k) | (r, _, k) <- widths] of
  Just narrow -> narrow
  Nothing -> error "unknown width rep"

full :: String -> String -> String
full rep prefix = prefix ++ suffixOf rep

comparisons, leaves :: String -> [String]
comparisons rep = map (full rep) ["eq", "ne", "lt", "le", "gt", "ge"]
leaves rep = map (full rep) ["plus", "sub", "times"]

local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
first, second, topID :: AstIdent
first = local "x" 0
second = local "y" 0
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawNested" Nothing Nothing
formalBinder :: String -> AstIdent -> AstBinder
formalBinder rep identity = AstBinder identity [AstRep rep] Nothing
intBinder :: AstIdent -> AstBinder
intBinder identity = AstBinder identity [AstRep "int"] Nothing
left, right :: AstArg
left = AstVar first
right = AstVar second
literal :: String -> String -> AstArg
literal rep = AstLitArg . NumberLiteral rep
cmp :: String -> AstArg -> AstArg -> AstExpr
cmp name a b = AstOp (PrimOp name) [a, b] [AstRep "int"] Nothing
leaf :: String -> String -> AstArg -> AstArg -> AstExpr
leaf rep name a b = AstOp (PrimOp name) [a, b] [AstRep rep] Nothing
node :: AstIdent -> String -> AstArg -> AstArg -> AstExpr -> AstExpr -> AstExpr
node identity name a b yes no = AstCase (cmp name a b) (intBinder identity) (PrimAlt (AstRep "int"))
  [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no]

-- The inner case reuses the same two formals: sized literals only arrive
-- wrapped in narrow/variable conversions, which this slice refuses, so the
-- inner equality arm below is structurally nested but not always reachable.
-- The reference model evaluates the same tree, so physical/reference agreement
-- still proves the lowering.
tree :: String -> String -> String -> String -> String -> AstExpr
tree rep outer inner a b c = node (local "case" 0) outer left right
  (node (local "case" 1) inner left right (leaf rep a left right) (leaf rep b left right))
  (leaf rep c left right)

baseBody :: String -> AstExpr
baseBody rep = tree rep (full rep "ne") (full rep "lt") (full rep "sub") (full rep "plus") (full rep "times")

document :: String -> AstExpr -> AstDoc
document rep body = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formalBinder rep first, formalBinder rep second]
      body (Just [AstRep rep]) Nothing)]] [] [] []
base :: String -> AstDoc
base rep = document rep (baseBody rep)
project :: AstDoc -> Either String Plan
project = projectSizedIntCaseTreePlan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc check = case project doc of
  Right plan -> validatePlan plan == Right () && check plan
  Left _ -> False
refused :: Either String a -> Bool
refused (Left reason) = not (null reason)
refused (Right _) = False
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
withTopID :: String -> (AstIdent -> AstIdent) -> AstDoc
withTopID rep change = mapTop (\b -> b {binderIdent = change (binderIdent b)}) (base rep)
withFirst :: String -> (AstBinder -> AstBinder) -> AstDoc
withFirst rep change = mapRhs rhs (base rep)
  where
    rhs (AstClosure update ccs free (a : rest) body reps deadEnd) =
      AstClosure update ccs free (change a : rest) body reps deadEnd
    rhs other = other
closureDoc :: String -> String -> String -> [AstIdent] -> [AstBinder] -> Maybe [AstRep] -> Maybe Bool -> AstDoc
closureDoc rep update ccs free args reps deadEnd =
  mapRhs (const (AstClosure update ccs free args (baseBody rep) reps deadEnd)) (base rep)
root :: String -> (AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> AstExpr) -> AstDoc
root rep change = case baseBody rep of
  AstCase scrut b kind alts -> document rep (change scrut b kind alts)
  other -> document rep other
mapArgs :: (AstArg -> AstArg) -> AstExpr -> AstExpr
mapArgs change (AstOp op args reps tycon) = AstOp op (map change args) reps tycon
mapArgs change (AstCase scrut b kind alts) = AstCase (mapArgs change scrut) b kind
  [AstAlt con binders (mapArgs change body) | AstAlt con binders body <- alts]
mapArgs _ other = other

-- Exact physical code for the int8 base tree (outer ne, inner lt, leaves
-- sub/plus/times): 56 ops, 5 labels. Every other width/comparison/leaf choice
-- keeps the same shape; only the narrow constant and branch normalization move.
expectedCode8 :: [Op]
expectedCode8 =
  [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
   OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4,
   OLLoad 2, OLLoad 4, OLCmp, OIfeq "case_taken_0",
   OLLoad 2, OLLoad 4, OLCmp, OIflt "case_taken_1",
   OLLoad 2, OLLoad 4, OLAdd, OLdcInt 56, OLShl, OLdcInt 56, OLShr, OLStore 6,
   OGoto "case_join_1",
   OLabel "case_taken_1" [0,1,2,4],
   OLLoad 2, OLLoad 4, OLSub, OLdcInt 56, OLShl, OLdcInt 56, OLShr, OLStore 6,
   OLabel "case_join_1" [0,1,2,4,6],
   OGoto "case_join_0",
   OLabel "case_taken_0" [0,1,2,4],
   OLLoad 2, OLLoad 4, OLMul, OLdcInt 56, OLShl, OLdcInt 56, OLShr, OLStore 6,
   OLabel "case_join_0" [0,1,2,4,6],
   OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

-- Only the v1.2 narrow pair carries the width; banks, branches, labels and
-- the tail are width-independent.
renarrow :: Integer -> [Op] -> [Op]
renarrow narrow = map replace
  where
    replace (OLdcInt 56) = OLdcInt narrow
    replace op = op

expectedCode :: String -> [Op]
expectedCode rep = renarrow (narrowOf rep) expectedCode8

shape :: AstDoc -> Bool
shape doc = accepted doc (\plan -> length (pCode plan) == 56
  && length [() | OLabel _ _ <- pCode plan] == 5 && roundTrip plan)

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("tree shape and roundtrip " ++ show (rep, outer, inner),
      shape (document rep (tree rep outer inner (full rep "sub") (full rep "plus") (full rep "times"))))
  | (rep, _, _) <- widths, outer <- comparisons rep, inner <- comparisons rep]
  ++ [("leaf shape and roundtrip " ++ show (rep, a, b, c),
      shape (document rep (tree rep (full rep "ne") (full rep "lt") a b c)))
  | (rep, _, _) <- widths, a <- leaves rep, b <- leaves rep, c <- leaves rep]
  ++ [("exact physical nested code " ++ rep,
      accepted (base rep) (\plan -> pCode plan == expectedCode rep))
  | (rep, _, _) <- widths]
  ++ [("slots/banks/reserved/RETURN2 " ++ rep, accepted (base rep) (\plan -> pSlots plan ==
      [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong] && pReserved plan == exactReserved
      && length [() | OIReturn <- pCode plan] == 1))
  | (rep, _, _) <- widths]
  ++ [("bound worker method hashes gate " ++ rep, accepted (base rep) (\plan ->
      pWorker plan == WorkerIdent "main" "Main" "rawNested" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7" && pDocHash plan == docHash && pSrcHash plan == sourceHash
      && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12))
  | (rep, _, _) <- widths]
  ++ [("reversed alternative order " ++ rep,
      accepted (root rep (\s b t alts -> AstCase s b t (reverse alts))) roundTrip)
  | (rep, _, _) <- widths]
  ++ [("global top ordinal zero retained selection " ++ rep,
      accepted (withTopID rep (\i -> i {identOrdinal = Just 0})) roundTrip)
  | (rep, _, _) <- widths]
  ++ [("uppercase hashes unchanged contract " ++ rep, case projectSizedIntCaseTreePlan wanted method
      (replicate 64 'A') (replicate 64 'B') (base rep) of Right plan -> roundTrip plan; Left _ -> False)
  | (rep, _, _) <- widths]
  ++ [("two comparisons fit " ++ rep,
      accepted (document rep (chain rep 2)) (\plan -> length (pCode plan) == 56
        && length [() | OLabel _ _ <- pCode plan] == 5 && roundTrip plan))
  | (rep, _, _) <- widths]

chain :: String -> Int -> AstExpr
chain rep = go 0
  where
    go :: Integer -> Int -> AstExpr
    go _ 0 = leaf rep (full rep "plus") left right
    go index count = node' index (full rep "lt") (go (index + 1) (count - 1)) (leaf rep (full rep "sub") right left)
    node' index name yes no = AstCase (cmp name left right) (intBinder (local "case" index))
      (PrimAlt (AstRep "int"))
      [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no]

bothArms :: String -> AstExpr
bothArms rep = node (local "case" 0) (full rep "ne") left right
  (node (local "case" 1) (full rep "lt") left right
    (leaf rep (full rep "sub") left right) (leaf rep (full rep "plus") left right))
  (node (local "case" 2) (full rep "gt") right left
    (leaf rep (full rep "plus") left right) (leaf rep (full rep "times") right left))

-- Independent source-shaped Integer formulas with explicit width wrapping,
-- distinct from the physical LONG stack/label execution below. This is a
-- pure model check, never a replacement for the independent native oracle.
sourceResult :: String -> AstExpr -> Int64 -> Int64 -> Maybe Int64
sourceResult rep body x y = fromInteger <$> eval (16 :: Int) body
  where
    bits :: Int
    bits = case rep of "int8" -> 8; "int16" -> 16; _ -> 32
    wrap n = (n + 2 ^ (bits - 1)) `mod` 2 ^ bits - 2 ^ (bits - 1)
    s = suffixOf rep
    arg (AstVar identity) | identity == first = Just (toInteger x)
                         | identity == second = Just (toInteger y)
    arg (AstLitArg (NumberLiteral _ value)) = case reads value :: [(Integer, String)] of
      [(n, "")] -> Just (wrap n)
      _ -> Nothing
    arg _ = Nothing
    eval fuel _ | fuel <= 0 = Nothing
    eval _ (AstOp (PrimOp name) [a,b] [AstRep "int"] Nothing) = do
      l <- arg a
      r <- arg b
      case lookup name [("eq" ++ s, l == r), ("ne" ++ s, l /= r), ("lt" ++ s, l < r),
                        ("le" ++ s, l <= r), ("gt" ++ s, l > r), ("ge" ++ s, l >= r)] of
        Just True -> Just 1
        Just False -> Just 0
        Nothing -> Nothing
    eval _ (AstOp (PrimOp name) [a,b] [AstRep leafRep] Nothing) | leafRep == rep = do
      l <- arg a
      r <- arg b
      case lookup name [("plus" ++ s, l + r), ("sub" ++ s, l - r), ("times" ++ s, l * r)] of
        Just value -> Just (wrap value)
        Nothing -> Nothing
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
runPlan plan x y = go (length code + 1) 0 [] [] (x, y)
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
          (OLShl : _, Small n : Wide v : rest) -> next (Wide (v `shiftL` fromInteger n) : rest) locals bank
          (OLShr : _, Small n : Wide v : rest) -> next (Wide (v `shiftR` fromInteger n) : rest) locals bank
          (OLCmp : _, Wide r : Wide l : rest) -> next (Small (if l < r then -1 else if l > r then 1 else 0) : rest) locals bank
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

inputs :: String -> [(Int64, Int64)]
inputs "int8" = [(0,1),(-1,1),(2,7),(7,2),(0,0),(-1,-1),(127,-128),(-128,127),(127,127),(0,127),(-128,-1),(1,-128)]
inputs "int16" = [(0,1),(-1,1),(2,7),(7,2),(0,0),(-1,-1),(32767,-32768),(-32768,32767),(32767,32767),(0,32767),(-32768,-1),(1,-32768)]
inputs _ = [(0,1),(-1,1),(2,7),(7,2),(0,0),(-1,-1),(2147483647,-2147483648),(-2147483648,2147483647),
  (2147483647,2147483647),(0,2147483647),(-2147483648,-1),(1,-2147483648)]

modelChecks :: [(String, Bool)]
modelChecks =
  [("physical/reference " ++ show (rep, outer, x, y),
      let body = tree rep outer (full rep "lt") (full rep "sub") (full rep "plus") (full rep "times")
      in accepted (document rep body) (\plan ->
        case sourceResult rep body x y of
          Just expected -> runPlan plan x y == Right (expected, y)
          Nothing -> False))
  | (rep, _, _) <- widths, outer <- comparisons rep, (x, y) <- inputs rep]
  ++ [("model sees inverted root branch " ++ rep, accepted (base rep) (\plan ->
      runPlan (plan {pCode = map invert (pCode plan)}) 2 7 /= runPlan plan 2 7))
  | (rep, _, _) <- widths]
  ++ [("model sees reversed operand order " ++ rep, accepted (base rep) (\plan ->
      runPlan (plan {pCode = map swap (pCode plan)}) 2 7 /= runPlan plan 2 7))
  | (rep, _, _) <- widths]
  where
    invert (OIflt label) = OIfeq label
    invert (OIfeq label) = OIflt label
    invert op = op
    swap (OLLoad 2) = OLLoad 4
    swap (OLLoad 4) = OLLoad 2
    swap op = op

negativeChecks :: [(String, Bool)]
negativeChecks = [("source refusal " ++ name, refused (project doc)) | (name, doc) <-
  [("missing worker", (base "int8") {astItems=[]})
  ,("selected string", (base "int8") {astItems=[AstString (AstBinder topID [AstRep "addr"] (Just False)) "00"]})
  ,("duplicate selected identity", let doc = base "int8" in doc {astItems=astItems doc ++ astItems doc})
  ,("same four fields different ord", let doc = base "int8"
      in doc {astItems=astItems doc ++ astItems (withTopID "int8" (\i -> i {identOrdinal=Just 1}))})
  ,("empty group", (base "int8") {astItems=[AstBindGroup True []]})
  ,("bad nonrecursive group", (base "int8") {astItems=[AstBindGroup False [topBinding "int8", topBinding "int8"]]})
  ,("wrong version", (base "int8") {astVersion="2.1-draft"}), ("empty module", (base "int8") {astModule=""})
  ,("top entity", withTopID "int8" (\i -> i {identEntity=ConstructorEntity}))
  ,("top namespace", withTopID "int8" (\i -> i {identNamespace="f",identParent=Just "F"}))
  ,("top parent", withTopID "int8" (\i -> i {identParent=Just "F"}))
  ,("top local", withTopID "int8" (\i -> i {identUnit=Nothing,identModule=Nothing,identOrdinal=Just 0}))
  ,("top ordinal", withTopID "int8" (\i -> i {identOrdinal=Just (-1)}))
  ,("top reps", mapTop (\b -> b {binderReps=[AstRep "int"]}) (base "int8"))
  ,("top exported absent", mapTop (\b -> b {binderExported=Nothing}) (base "int8"))
  ,("machine-word formal", withFirst "int8" (\b -> b {binderReps=[AstRep "int"]}))
  ,("first exported", withFirst "int8" (\b -> b {binderExported=Just False}))
  ,("first entity", withFirst "int8" (\b -> b {binderIdent=first {identEntity=TyconEntity}}))
  ,("first namespace", withFirst "int8" (\b -> b {binderIdent=first {identNamespace="f",identParent=Just "F"}}))
  ,("first parent", withFirst "int8" (\b -> b {binderIdent=first {identParent=Just "F"}}))
  ,("first qualified", withFirst "int8" (\b -> b {binderIdent=first {identUnit=Just "main",identModule=Just "Main"}}))
  ,("first ord absent", withFirst "int8" (\b -> b {binderIdent=first {identOrdinal=Nothing}}))
  ,("first ord too large", withFirst "int8" (\b -> b {binderIdent=first {identOrdinal=Just 2147483648}}))
  ,("first empty name", withFirst "int8" (\b -> b {binderIdent=first {identName=""}}))
  ,("mixed formal widths", withFirst "int8" (\b -> b {binderReps=[AstRep "int16"]}))
  ,("capture", closureDoc "int8" "reentrant" "current" [first]
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int8"]) Nothing)
  ,("update", closureDoc "int8" "updatable" "current" []
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int8"]) Nothing)
  ,("unknown ccs", closureDoc "int8" "reentrant" "unknown" []
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int8"]) Nothing)
  ,("wrong result reps", closureDoc "int8" "reentrant" "current" []
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int"]) Nothing)
  ,("result width differs", closureDoc "int8" "reentrant" "current" []
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int16"]) Nothing)
  ,("absent result reps", closureDoc "int8" "reentrant" "current" []
      [formalBinder "int8" first, formalBinder "int8" second] Nothing Nothing)
  ,("dead end", closureDoc "int8" "reentrant" "current" []
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int8"]) (Just True))
  ,("dead end false", closureDoc "int8" "reentrant" "current" []
      [formalBinder "int8" first, formalBinder "int8" second] (Just [AstRep "int8"]) (Just False))
  ,("one formal", closureDoc "int8" "reentrant" "current" [] [formalBinder "int8" first] (Just [AstRep "int8"]) Nothing)
  ,("duplicate formals", closureDoc "int8" "reentrant" "current" []
      [formalBinder "int8" first, formalBinder "int8" first] (Just [AstRep "int8"]) Nothing)
  ,("no nested case", document "int8" (node (local "case" 0) (full "int8" "lt") left right
      (leaf "int8" (full "int8" "plus") left right) (leaf "int8" (full "int8" "sub") left right)))
  ,("direct leaf", document "int8" (leaf "int8" (full "int8" "plus") left right))
  ,("machine-word comparison", root "int8" (\_ b t a -> AstCase (cmp "<#" left right) b t a))
  ,("wrong width comparison", root "int8" (\_ b t a -> AstCase (cmp "eqInt16#" left right) b t a))
  ,("arithmetic scrutinee", root "int8" (\_ b t a -> AstCase (leaf "int8" (full "int8" "plus") left right) b t a))
  ,("wrong alt type", root "int8" (\s b _ a -> AstCase s b PolyAlt a))
  ,("case binder collides formal", root "int8" (\s _ t a -> AstCase s (intBinder first) t a))
  ,("case binder collides nested", root "int8" (\s _ t a -> AstCase s (intBinder (local "case" 1)) t a))
  ,("case binder reps", root "int8" (\s b t a -> AstCase s (b {binderReps=[]}) t a))
  ,("case binder sized reps", root "int8" (\s b t a -> AstCase s (b {binderReps=[AstRep "int8"]}) t a))
  ,("case binder exported", root "int8" (\s b t a -> AstCase s (b {binderExported=Just False}) t a))
  ,("case binder entity", root "int8" (\s b t a -> AstCase s (b {binderIdent=(binderIdent b) {identEntity=TyconEntity}}) t a))
  ,("case binder qualified", root "int8" (\s b t a ->
      AstCase s (b {binderIdent=(binderIdent b) {identUnit=Just "main",identModule=Just "Main"}}) t a))
  ,("case binder ordinal absent", root "int8" (\s b t a ->
      AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Nothing}}) t a))
  ,("case binder ordinal negative", root "int8" (\s b t a ->
      AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Just (-1)}}) t a))
  ,("case binder ordinal huge", root "int8" (\s b t a ->
      AstCase s (b {binderIdent=(binderIdent b) {identOrdinal=Just 2147483648}}) t a))
  ,("case binder parent", root "int8" (\s b t a ->
      AstCase s (b {binderIdent=(binderIdent b) {identParent=Just "F"}}) t a))
  ,("missing alt", root "int8" (\s b t _ -> AstCase s b t []))
  ,("duplicate DEFAULT", root "int8" (\s b t _ -> AstCase s b t
      (replicate 2 (AstAlt DefaultAlt [] (leaf "int8" (full "int8" "plus") left right)))))
  ,("alt binders", root "int8" (\s b t _ -> AstCase s b t
      [AstAlt (LitAlt (NumberLiteral "int" "1")) [intBinder (local "z" 0)] (baseBody "int8"),
       AstAlt DefaultAlt [] (leaf "int8" (full "int8" "plus") left right)]))
  ,("literal zero alt", root "int8" (\s b t _ -> AstCase s b t
      [AstAlt (LitAlt (NumberLiteral "int" "0")) [] (baseBody "int8"),
       AstAlt DefaultAlt [] (leaf "int8" (full "int8" "plus") left right)]))
  ,("comparison result_tycon", root "int8" (\_ b t a -> AstCase
      (AstOp (PrimOp (full "int8" "lt")) [left,right] [AstRep "int"] (Just topID)) b t a))
  ,("comparison wrong reps", root "int8" (\_ b t a -> AstCase
      (AstOp (PrimOp (full "int8" "lt")) [left,right] [AstRep "word"] Nothing) b t a))
  ,("both arms exceed instruction cap", document "int8" (bothArms "int8"))
  ,("sibling case collision", document "int8" (node (local "case" 0) (full "int8" "ne") left right
      (node (local "case" 1) (full "int8" "lt") left right
        (leaf "int8" (full "int8" "sub") left right) (leaf "int8" (full "int8" "plus") left right))
      (node (local "case" 1) (full "int8" "gt") right left
        (leaf "int8" (full "int8" "plus") left right) (leaf "int8" (full "int8" "times") right left))))
  ,("case-variable use", document "int8" (mapArgs
      (\a -> if a == left then AstVar (local "case" 0) else a) (baseBody "int8")))
  ,("out of scope var", document "int8" (mapArgs
      (\a -> if a == left then AstVar (local "other" 0) else a) (baseBody "int8")))
  ,("same name different ord", document "int8" (mapArgs
      (\a -> if a == left then AstVar (first {identOrdinal=Just 1}) else a) (baseBody "int8")))
  ,("literal operand", document "int8" (mapArgs
      (\a -> if a == left then literal "int8" "0" else a) (baseBody "int8")))
  ,("constructor rhs", mapRhs (const (AstConRhs "current" constructorID [left,right] Nothing)) (base "int8"))
  ,("app", document "int8" (AstApp topID [])), ("let", document "int8" (AstLet False [] (baseBody "int8")))
  ,("LNE", document "int8" (AstLetNoEscape False [] (baseBody "int8")))
  ,("tick", document "int8" (AstTick "source" (baseBody "int8")))
  ,("constructor leaf", replaceLeaf (AstCon constructorID [left,right] [[AstRep "int8"]]))
  ,("literal-only leaf", replaceLeaf (AstLit (NumberLiteral "int8" "1")))
  ,("foreign leaf", replaceLeaf (AstOp (ForeignDynamic "ccall" "safe") [left,right] [AstRep "int8"] Nothing))
  ,("primitive call leaf", replaceLeaf (AstOp (PrimCall "f" "main") [left,right] [AstRep "int8"] Nothing))
  ,("wrong leaf op", replaceLeaf (leaf "int8" "quotInt#" left right))
  ,("machine-word leaf", replaceLeaf (cmp "+#" left right))
  ,("mixed width leaf", replaceLeaf (leaf "int16" "plusInt16#" left right))
  ,("narrow leaf", replaceLeaf (AstOp (PrimOp "narrow8Int#") [left] [AstRep "int"] Nothing))
  ,("wrong op reps", replaceLeaf (AstOp (PrimOp (full "int8" "plus")) [left,right] [AstRep "word"] Nothing))
  ,("wrong result_tycon", replaceLeaf (AstOp (PrimOp (full "int8" "plus")) [left,right] [AstRep "int8"] (Just topID)))
  ,("wrong arity", replaceLeaf (AstOp (PrimOp (full "int8" "plus")) [left] [AstRep "int8"] Nothing))
  ,("instruction cap", document "int8" (chain "int8" 3)), ("label traversal cap", document "int8" (chain "int8" 8))
  ,("selection cap", (base "int8") {astItems=replicate 65538 (AstString (AstBinder otherID [] (Just False)) "")})]]
  ++ [("literal refusal " ++ value, refused (project (document "int8"
      (mapArgs (\a -> if a == left then literal "int8" value else a) (baseBody "int8")))))
     | value <- ["", "-0", "+1", "01", "1.0", "1e0", " 1", "127", "128", "-129", replicate 21 '1', "١"]]
  where
    topBinding rep = AstBind (AstBinder topID [AstRep "lifted"] (Just False))
      (AstClosure "reentrant" "current" [] [formalBinder rep first, formalBinder rep second]
        (baseBody rep) (Just [AstRep rep]) Nothing)
    otherID = topID {identName="other"}
    constructorID = AstIdent ConstructorEntity (Just "main") (Just "Main") "d" "Box" Nothing Nothing
    replaceLeaf expression = document "int8" (node (local "case" 0) (full "int8" "ne") left right
      (node (local "case" 1) (full "int8" "lt") left right expression
        (leaf "int8" (full "int8" "plus") left right))
      (leaf "int8" (full "int8" "times") left right))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("parameter " ++ name, refused result) | (name,result) <-
    [("bank x", projectSizedIntCaseTreePlan wanted (method {msBankX=1}) docHash sourceHash (base "int8"))
    ,("bank y", projectSizedIntCaseTreePlan wanted (method {msBankY=0}) docHash sourceHash (base "int8"))
    ,("method leading zero", projectSizedIntCaseTreePlan wanted (method {msName="b01"}) docHash sourceHash (base "int8"))
    ,("method huge", projectSizedIntCaseTreePlan wanted (method {msName="b2147483648"}) docHash sourceHash (base "int8"))
    ,("method wrong owner", projectSizedIntCaseTreePlan wanted
        (method {msOwner="elsewhere"}) docHash sourceHash (base "int8"))
    ,("method malformed", projectSizedIntCaseTreePlan wanted (method {msName="b-1"}) docHash sourceHash (base "int8"))
    ,("wanted ns", projectSizedIntCaseTreePlan (wanted {wwNs="f"}) method docHash sourceHash (base "int8"))
    ,("wrong wanted", projectSizedIntCaseTreePlan (wanted {wwModule="Other"}) method docHash sourceHash (base "int8"))
    ,("doc hash", projectSizedIntCaseTreePlan wanted method (replicate 63 'a') sourceHash (base "int8"))
    ,("source hash", projectSizedIntCaseTreePlan wanted method docHash (replicate 64 'z') (base "int8"))]]

layoutChecks :: [(String, Bool)]
layoutChecks = [("layout refuses " ++ name, accepted (base "int8") (\plan -> isLeft (validatePlan (change plan))))
  | (name,change) <-
    [("downgraded v1 gate refuses shifts", \p -> p {pAdmission=(pAdmission p) {aGate=planGate}})
    ,("backward goto", \p -> p {pCode=map backward (pCode p)})
    ,("missing target", \p -> p {pCode=map missing (pCode p)})
    ,("uninitialized result", \p -> p {pCode=map early (pCode p)})
    ,("slot overlap", \p -> p {pSlots=SlotDecl 3 2 TyLong:pSlots p})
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

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ negativeChecks ++ parameterChecks ++ layoutChecks
  outcomes <- mapM (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name) >> return ok) checks
  putStrLn (show (length (filter id outcomes)) ++ "/" ++ show (length checks) ++ " pure sized Int8/16/32 case-tree checks")
  if and outcomes then return () else exitFailure
