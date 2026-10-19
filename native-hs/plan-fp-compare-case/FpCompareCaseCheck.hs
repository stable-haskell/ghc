-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused projector checks; synthetic AST is admission evidence only.
-- Fresh pinned native/JAR edge execution remains UNRUN.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Word (Word32, Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import FpCompareCase (projectFpCompareCasePlan)

wantedF, wantedD, wantedEF, wantedED :: WantedWorker
wantedFLe, wantedFGt, wantedFGe, wantedFNe :: WantedWorker
wantedDLe, wantedDGt, wantedDGe, wantedDNe :: WantedWorker
wantedF = WantedWorker "main" "Main" "rawFloatLtCase" "v"
wantedD = WantedWorker "main" "Main" "rawDoubleLtCase" "v"
wantedEF = WantedWorker "main" "Main" "rawFloatEqCase" "v"
wantedED = WantedWorker "main" "Main" "rawDoubleEqCase" "v"
wantedFLe = WantedWorker "main" "Main" "rawFloatLeCase" "v"
wantedFGt = WantedWorker "main" "Main" "rawFloatGtCase" "v"
wantedFGe = WantedWorker "main" "Main" "rawFloatGeCase" "v"
wantedFNe = WantedWorker "main" "Main" "rawFloatNeCase" "v"
wantedDLe = WantedWorker "main" "Main" "rawDoubleLeCase" "v"
wantedDGt = WantedWorker "main" "Main" "rawDoubleGtCase" "v"
wantedDGe = WantedWorker "main" "Main" "rawDoubleGeCase" "v"
wantedDNe = WantedWorker "main" "Main" "rawDoubleNeCase" "v"
methodF, methodD, methodEF, methodED :: MethodSpec
methodFLe, methodFGt, methodFGe, methodFNe :: MethodSpec
methodDLe, methodDGt, methodDGe, methodDNe :: MethodSpec
methodF = MethodSpec "hs/main/Main" "b71" 0 1
methodD = MethodSpec "hs/main/Main" "b72" 0 1
methodEF = MethodSpec "hs/main/Main" "b73" 0 1
methodED = MethodSpec "hs/main/Main" "b74" 0 1
methodFLe = MethodSpec "hs/main/Main" "b75" 0 1
methodFGt = MethodSpec "hs/main/Main" "b76" 0 1
methodFGe = MethodSpec "hs/main/Main" "b77" 0 1
methodFNe = MethodSpec "hs/main/Main" "b78" 0 1
methodDLe = MethodSpec "hs/main/Main" "b79" 0 1
methodDGt = MethodSpec "hs/main/Main" "b80" 0 1
methodDGe = MethodSpec "hs/main/Main" "b81" 0 1
methodDNe = MethodSpec "hs/main/Main" "b82" 0 1
-- Kept local so the production projector exports only its public entry point.
data FpLane = FpFloat | FpDouble deriving (Eq, Show)
data FpPredicate = FpLess | FpLessEq | FpGreater | FpGreaterEq | FpEqual | FpNotEqual
  deriving (Eq, Show)

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

leftID, rightID, caseID :: AstIdent
leftID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
rightID = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
caseID = AstIdent BindingEntity Nothing Nothing "v" "scrut" Nothing (Just 2)
local :: AstIdent -> [AstRep] -> AstBinder
local ident reps = AstBinder ident reps Nothing

topID :: String -> AstIdent
topID name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing

laneRep :: FpLane -> String
laneRep FpFloat = "float"
laneRep FpDouble = "double"

operation :: FpLane -> FpPredicate -> String
operation FpFloat FpLess = "ltFloat#"
operation FpDouble FpLess = "<##"
operation FpFloat FpEqual = "eqFloat#"
operation FpDouble FpEqual = "==##"
operation FpFloat FpLessEq = "leFloat#"
operation FpFloat FpGreater = "gtFloat#"
operation FpFloat FpGreaterEq = "geFloat#"
operation FpFloat FpNotEqual = "neFloat#"
operation FpDouble FpLessEq = "<=##"
operation FpDouble FpGreater = ">##"
operation FpDouble FpGreaterEq = ">=##"
operation FpDouble FpNotEqual = "/=##"

body :: FpLane -> FpPredicate -> AstExpr
body lane predicate = AstCase
  (AstOp (PrimOp (operation lane predicate)) [AstVar leftID, AstVar rightID] [AstRep "int"] Nothing)
  (local caseID [AstRep "int"]) (PrimAlt (AstRep "int"))
  [ AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "29"))
  , AstAlt (LitAlt (NumberLiteral "int" "1")) [] (AstLit (NumberLiteral "int" "17")) ]

document :: FpLane -> FpPredicate -> AstDoc
document lane predicate = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder (topID workerName) [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [local leftID [AstRep rep], local rightID [AstRep rep]]
      (body lane predicate) (Just [AstRep "int"]) Nothing)]] [] [] []
  where
    workerName = case (lane, predicate) of
      (FpFloat, FpLess) -> wwName wantedF
      (FpDouble, FpLess) -> wwName wantedD
      (FpFloat, FpEqual) -> wwName wantedEF
      (FpDouble, FpEqual) -> wwName wantedED
      (FpFloat, FpLessEq) -> wwName wantedFLe
      (FpFloat, FpGreater) -> wwName wantedFGt
      (FpFloat, FpGreaterEq) -> wwName wantedFGe
      (FpFloat, FpNotEqual) -> wwName wantedFNe
      (FpDouble, FpLessEq) -> wwName wantedDLe
      (FpDouble, FpGreater) -> wwName wantedDGt
      (FpDouble, FpGreaterEq) -> wwName wantedDGe
      (FpDouble, FpNotEqual) -> wwName wantedDNe
    rep = laneRep lane

projectF, projectD, projectEF, projectED :: AstDoc -> Either String Plan
projectF = projectFpCompareCasePlan wantedF methodF docHash sourceHash
projectD = projectFpCompareCasePlan wantedD methodD docHash sourceHash
projectEF = projectFpCompareCasePlan wantedEF methodEF docHash sourceHash
projectED = projectFpCompareCasePlan wantedED methodED docHash sourceHash

floatDoc, doubleDoc, floatEqDoc, doubleEqDoc :: AstDoc
floatDoc = document FpFloat FpLess
doubleDoc = document FpDouble FpLess
floatEqDoc = document FpFloat FpEqual
doubleEqDoc = document FpDouble FpEqual

physicalCode :: FpLane -> FpPredicate -> [Op]
physicalCode lane predicate =
  [OLabel "entry" [0,1]
  ,OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4]
  ++ (case lane of
        FpFloat -> [OLLoad 2,OL2I,OIntBitsToFloat,OLLoad 4,OL2I,OIntBitsToFloat]
        FpDouble -> [OLLoad 2,OLongBitsToDouble,OLLoad 4,OLongBitsToDouble])
  ++ (cmpCode lane predicate)
  ++ (if trueBranch predicate
        then [OLdcLong 29, OLStore 6, OGoto "case_join"
             ,OLabel "case_true" [0,1,2,4], OLdcLong 17, OLStore 6]
        else [OLdcLong 17, OLStore 6, OGoto "case_join"
             ,OLabel "case_false" [0,1,2,4], OLdcLong 29, OLStore 6])
  ++ [OLabel "case_join" [0,1,2,4,6]
     ,OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
  where
    trueBranch selectedPredicate = selectedPredicate `elem` [FpLess, FpLessEq, FpEqual]
    cmpCode selectedLane selectedPredicate =
      let cmp = case (selectedLane, selectedPredicate) of
            (FpFloat, FpGreater) -> OFCmpL
            (FpDouble, FpGreater) -> ODCmpL
            (FpFloat, FpGreaterEq) -> OFCmpL
            (FpDouble, FpGreaterEq) -> ODCmpL
            (FpFloat, _) -> OFCmpG
            (FpDouble, _) -> ODCmpG
          reloadCompare = case selectedLane of
            FpFloat -> [OLLoad 2, OL2I, OIntBitsToFloat, OLLoad 4, OL2I, OIntBitsToFloat, cmp]
            FpDouble -> [OLLoad 2, OLongBitsToDouble, OLLoad 4, OLongBitsToDouble, cmp]
          branches = case selectedPredicate of
            FpLess -> [cmp, OIflt "case_true"]
            FpLessEq -> [cmp, OIflt "case_true"] ++ reloadCompare ++ [OIfeq "case_true"]
            FpGreater -> [cmp, OIflt "case_false"] ++ reloadCompare ++ [OIfeq "case_false"]
            FpGreaterEq -> [cmp, OIflt "case_false"]
            FpEqual -> [cmp, OIfeq "case_true"]
            FpNotEqual -> [cmp, OIfeq "case_false"]
      in branches

accepted :: Either String Plan -> FpLane -> FpPredicate -> String -> Bool
accepted result lane predicate name = case result of
  Right plan -> validatePlan plan == Right ()
    && pWorker plan == WorkerIdent "main" "Main" name "v"
    && pMethod plan == MethodRef "hs/main/Main" (methodName lane predicate)
    && pDocHash plan == docHash && pSrcHash plan == sourceHash
    && aGate (pAdmission plan) == planGateV16
    && pReserved plan == exactReserved
    && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    && pCode plan == physicalCode lane predicate
    && length (pCode plan) == (if lane == FpFloat then 33 else 31)
      + (if predicate `elem` [FpLessEq, FpGreater] then if lane == FpFloat then 8 else 6 else 0)
    && roundTrip plan
  Left _ -> False
  where
    roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

methodName :: FpLane -> FpPredicate -> String
methodName FpFloat FpLess = "b71"
methodName FpDouble FpLess = "b72"
methodName FpFloat FpEqual = "b73"
methodName FpDouble FpEqual = "b74"
methodName FpFloat FpLessEq = "b75"
methodName FpFloat FpGreater = "b76"
methodName FpFloat FpGreaterEq = "b77"
methodName FpFloat FpNotEqual = "b78"
methodName FpDouble FpLessEq = "b79"
methodName FpDouble FpGreater = "b80"
methodName FpDouble FpGreaterEq = "b81"
methodName FpDouble FpNotEqual = "b82"

renameWorker :: String -> Maybe Integer -> AstDoc -> AstDoc
renameWorker name ordinalValue doc = doc {astItems = map renameItem (astItems doc)}
  where
    renameItem (AstBindGroup recursive binds) = AstBindGroup recursive (map renameBind binds)
    renameItem item = item
    renameBind (AstBind binder rhs) =
      let ident = binderIdent binder
          renamed = binder {binderIdent = ident {identName = name, identOrdinal = ordinalValue}}
      in AstBind renamed rhs

setBody :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
setBody change doc = doc {astItems = map changeItem (astItems doc)}
  where
    changeItem (AstBindGroup rec binds) = AstBindGroup rec
      [AstBind binder (case rhs of
          closure@AstClosure {} -> closure {closureBody = change (closureBody closure)}
          other -> other) | AstBind binder rhs <- binds]
    changeItem item = item

refusals :: [(String, Bool)]
refusals =
  [ ("wrong lane operation", isLeft (projectF (setBody (const (body FpDouble FpLess)) floatDoc)))
  , ("unsupported comparison operation", isLeft (projectF (setBody
      (\expr -> case expr of
        AstCase (AstOp _ args reps tycon) binder tag alts ->
          AstCase (AstOp (PrimOp "unsupportedFloatCompare#") args reps tycon) binder tag alts
        other -> other) floatDoc)))
  , ("operator does not match formal lane", isLeft (projectF (setBody
      (const (body FpDouble FpEqual)) floatDoc)))
  , ("mixed formal reps", isLeft (projectF (floatDoc
      {astItems = case astItems floatDoc of
        [AstBindGroup rec [AstBind b r@AstClosure {closureArgs = [x,y]}]] ->
          [AstBindGroup rec [AstBind b (r {closureArgs = [x,y {binderReps=[AstRep "double"]}]})]]
        items -> items})))
  , ("case is not direct operator", isLeft (projectF (setBody (const (AstTick "source" (body FpFloat FpLess))) floatDoc)))
  , ("wrong compare argument order", isLeft (projectF (setBody
      (\expr -> case expr of AstCase (AstOp op _ reps tycon) b t as -> AstCase (AstOp op [AstVar rightID,AstVar leftID] reps tycon) b t as; other -> other)
      floatDoc)))
  , ("wrong case alternative type", isLeft (projectD (setBody
      (\expr -> case expr of AstCase scrut b _ as -> AstCase scrut b (PrimAlt (AstRep "double")) as; other -> other)
      doubleDoc)))
  , ("wrong comparison tag", isLeft (projectD (setBody
      (\expr -> case expr of AstCase scrut b t [def, AstAlt (LitAlt _) bs rhs] -> AstCase scrut b t [def, AstAlt (LitAlt (NumberLiteral "int" "0")) bs rhs]; other -> other)
      doubleDoc)))
  , ("duplicate return arms refuse", isLeft (projectF (setBody
      (\expr -> case expr of
        AstCase scrut b t [def, AstAlt con binders _] ->
          AstCase scrut b t [def, AstAlt con binders (AstLit (NumberLiteral "int" "29"))]
        other -> other)
      floatDoc)))
  , ("changed worker identity refuses", isLeft (projectFpCompareCasePlan
      (wantedF {wwName="other"}) methodF docHash sourceHash floatDoc)
      && isLeft (projectFpCompareCasePlan (wantedEF {wwName="rawFloatLtCase"}) methodEF docHash sourceHash floatEqDoc))
  , ("duplicate selected full identity refuses", isLeft (projectF
      (floatDoc {astItems = astItems floatDoc ++ astItems floatDoc})))
  , ("method bank and hash mismatches refuse",
      isLeft (projectFpCompareCasePlan wantedF (methodF {msBankX=3}) docHash sourceHash floatDoc)
      && isLeft (projectF (floatDoc {astVersion="2.1"})))
  ]

-- Independent high-level edge facts for the source fixtures. This is a
-- lightweight host check, not a substitute for the pinned native oracle.
floatWords, floatEqWords :: [(Word32,Word32)]
floatWords =
  [(0x00000000,0x3f800000),(0x3f800000,0x00000000),(0x80000000,0x00000000)
  ,(0x00000000,0x80000000),(0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345)
  ,(0xff800000,0x7f800000),(0x00000001,0x00000000),(0xbf800000,0x00000000)]
  ++ [(0x7f800000,0x7f800000)]
floatEqWords = floatWords
doubleWords, doubleEqWords :: [(Word64,Word64)]
doubleWords =
  [(0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000)
  ,(0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000)
  ,(0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001)
  ,(0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000)
  ,(0xbff0000000000000,0x0000000000000000),(0x7ff0000000000000,0x7ff0000000000000)]
doubleEqWords = doubleWords

edgeChecks :: [(String,Bool)]
edgeChecks =
  [ ("Float NaN and signed-zero edges are non-less", map floatResult floatWords == [17,29,29,29,29,29,17,29,17,29])
  , ("Double NaN and signed-zero edges are non-less", map doubleResult doubleWords == [17,29,29,29,29,29,17,29,17,29])
  , ("Float <=, NaN and signed-zero edges", map (floatResultFor FpLessEq) floatWords == [17,29,17,17,29,29,17,29,17,17])
  , ("Double <=, NaN and signed-zero edges", map (doubleResultFor FpLessEq) doubleWords == [17,29,17,17,29,29,17,29,17,17])
  , ("Float >, NaN and signed-zero edges", map (floatResultFor FpGreater) floatWords == [29,17,29,29,29,29,29,17,29,29])
  , ("Double >, NaN and signed-zero edges", map (doubleResultFor FpGreater) doubleWords == [29,17,29,29,29,29,29,17,29,29])
  , ("Float >=, NaN and signed-zero edges", map (floatResultFor FpGreaterEq) floatWords == [29,17,17,17,29,29,29,17,29,17])
  , ("Double >=, NaN and signed-zero edges", map (doubleResultFor FpGreaterEq) doubleWords == [29,17,17,17,29,29,29,17,29,17])
  , ("Float ==, NaN and signed-zero edges", map (floatResultFor FpEqual) floatEqWords == [29,29,17,17,29,29,29,29,29,17])
  , ("Double ==, NaN and signed-zero edges", map (doubleResultFor FpEqual) doubleEqWords == [29,29,17,17,29,29,29,29,29,17])
  , ("Float /=, NaN and signed-zero edges", map (floatResultFor FpNotEqual) floatWords == [17,17,29,29,17,17,17,17,17,29])
  , ("Double /=, NaN and signed-zero edges", map (doubleResultFor FpNotEqual) doubleWords == [17,17,29,29,17,17,17,17,17,29])
  ]
  where
    floatResult :: (Word32,Word32) -> Int
    floatResult (x,y) = if castWord32ToFloat x < castWord32ToFloat y then 17 else 29
    doubleResult :: (Word64,Word64) -> Int
    doubleResult (x,y) = if castWord64ToDouble x < castWord64ToDouble y then 17 else 29
    floatResultFor :: FpPredicate -> (Word32,Word32) -> Int
    floatResultFor predicate (x,y) = if test predicate (castWord32ToFloat x) (castWord32ToFloat y) then 17 else 29
    doubleResultFor :: FpPredicate -> (Word64,Word64) -> Int
    doubleResultFor predicate (x,y) = if test predicate (castWord64ToDouble x) (castWord64ToDouble y) then 17 else 29
    test :: Ord a => FpPredicate -> a -> a -> Bool
    test FpLess x y = x < y
    test FpLessEq x y = x <= y
    test FpGreater x y = x > y
    test FpGreaterEq x y = x >= y
    test FpEqual x y = x == y
    test FpNotEqual x y = x /= y

checks :: [(String,Bool)]
checks =
  [ ("Float exact v1.6 plan", accepted (projectF floatDoc) FpFloat FpLess (wwName wantedF))
  , ("Float less accepts arbitrary ordinal-bearing identity",
      accepted (projectFpCompareCasePlan (wantedF {wwName="renamedFloatLess"}) methodF docHash sourceHash
        (renameWorker "renamedFloatLess" (Just 7) floatDoc)) FpFloat FpLess "renamedFloatLess")
  , ("Double exact v1.6 plan", accepted (projectD doubleDoc) FpDouble FpLess (wwName wantedD))
  , ("Double less accepts arbitrary ordinal-bearing identity",
      accepted (projectFpCompareCasePlan (wantedD {wwName="renamedDoubleLess"}) methodD docHash sourceHash
        (renameWorker "renamedDoubleLess" (Just 8) doubleDoc)) FpDouble FpLess "renamedDoubleLess")
  , ("Float equality exact v1.6 plan", accepted (projectEF floatEqDoc) FpFloat FpEqual (wwName wantedEF))
  , ("Float equality accepts arbitrary ordinal-bearing identity",
      accepted (projectFpCompareCasePlan (wantedEF {wwName="renamedFloatEqual"}) methodEF docHash sourceHash
        (renameWorker "renamedFloatEqual" (Just 9) floatEqDoc)) FpFloat FpEqual "renamedFloatEqual")
  , ("Double equality exact v1.6 plan", accepted (projectED doubleEqDoc) FpDouble FpEqual (wwName wantedED))
  , ("Double equality accepts arbitrary ordinal-bearing identity",
      accepted (projectFpCompareCasePlan (wantedED {wwName="renamedDoubleEqual"}) methodED docHash sourceHash
        (renameWorker "renamedDoubleEqual" (Just 10) doubleEqDoc)) FpDouble FpEqual "renamedDoubleEqual")
  , ("Float <= exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedFLe methodFLe docHash sourceHash (document FpFloat FpLessEq))
      FpFloat FpLessEq (wwName wantedFLe))
  , ("Float > exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedFGt methodFGt docHash sourceHash (document FpFloat FpGreater))
      FpFloat FpGreater (wwName wantedFGt))
  , ("Float >= exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedFGe methodFGe docHash sourceHash (document FpFloat FpGreaterEq))
      FpFloat FpGreaterEq (wwName wantedFGe))
  , ("Float /= exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedFNe methodFNe docHash sourceHash (document FpFloat FpNotEqual))
      FpFloat FpNotEqual (wwName wantedFNe))
  , ("Double <= exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedDLe methodDLe docHash sourceHash (document FpDouble FpLessEq))
      FpDouble FpLessEq (wwName wantedDLe))
  , ("Double > exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedDGt methodDGt docHash sourceHash (document FpDouble FpGreater))
      FpDouble FpGreater (wwName wantedDGt))
  , ("Double >= exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedDGe methodDGe docHash sourceHash (document FpDouble FpGreaterEq))
      FpDouble FpGreaterEq (wwName wantedDGe))
  , ("Double /= exact v1.6 plan", accepted
      (projectFpCompareCasePlan wantedDNe methodDNe docHash sourceHash (document FpDouble FpNotEqual))
      FpDouble FpNotEqual (wwName wantedDNe))
  , ("Float and Double cases reject unsupported shapes", all snd refusals)
  ] ++ edgeChecks

main :: IO ()
main = do
  let failed = [name | (name,ok) <- checks, not ok]
  unless (null failed) (mapM_ (hPutStrLn stderr) failed >> exitFailure)
  unless (length [() | (_,ok) <- checks, ok] == length checks)
    (hPutStrLn stderr "check accounting mismatch" >> exitFailure)
  putStrLn ("FP compare-case projector checks passed: " ++ show (length checks))
