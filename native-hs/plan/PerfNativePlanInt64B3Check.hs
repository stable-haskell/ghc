-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | B3 native plan Int64 single-pass check: the fused strict validators
-- across the @native-hs/plan/@ Int\/Int64 lanes keep byte-identical
-- verdicts, outputs and error strings.
--
-- 'Note [B3 Native Plan Int64 Perf]' in 'Int64Arithmetic' fuses the
-- remaining repeated linear scans ('canonicalOrd', 'int64TextBounds',
-- 'canonicalMethod', 'bankLabel', 'canonicalLabel',
-- 'int64LiteralBounds', shift-count 'canonical', 'hasNoDupsOn',
-- 'hasNoDupsOnShow') into single strict passes. Every leg below pins
-- the fused shape against the old multi-traversal contract: the
-- exported duplicate probes against independent @nub@ oracles, and
-- every unexported validator end-to-end through its public projector
-- (admit plus exact refusal strings on each side of every boundary).
-- Run from the repository root:
--
-- > ghc --make native-hs/plan/PerfNativePlanInt64B3Check.hs -o /tmp/perf-native-plan-int64-b3-check \
-- >   -inative-hs/plan -inative-hs/jstg -inative-hs/driver -inative-hs/codegen
-- > /tmp/perf-native-plan-int64-b3-check
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.List (nub, sort)
import qualified Int1632Arithmetic as I1632A
import qualified Int1632Predicate as I1632P
import qualified Int64Arithmetic as I64A
import qualified Int64ArithmeticLiteral as I64AL
import qualified Int64CaseTree as I64CT
import qualified Int64Chain as I64C
import qualified Int64EqualityCase as I64E
import qualified Int64Negate as I64N
import qualified Int64OrderCase as I64O
import qualified Int64Predicate as I64P
import qualified Int64PredicateLiteral as I64PL
import qualified Int64QuotRem as I64QR
import qualified Int64Shift as I64S
import qualified Int64ShiftLiteral as I64SL
import qualified Int64ToInt as I64TI
import qualified Int64Word64Cast as I64W
import qualified Int8Arithmetic as I8A
import qualified Int8Predicate as I8P
import qualified IntArithmetic as IA
import qualified IntArithmeticLiteral as IAL
import qualified IntBit as IB
import qualified IntBitCaseTree as IBCT
import qualified IntBitLiteral as IBL
import qualified IntCaseTree as ICT
import qualified IntChain as IC
import qualified IntChainThree as IC3
import qualified IntComplement as ICo
import qualified IntJoin as IJ
import qualified IntNarrow as INa
import qualified IntNegate as INe
import qualified IntNonTailCallFrame as INTF
import qualified IntNonTailCallShape as INTS
import qualified IntOrderCase as IOC
import qualified IntPredicate as IP
import qualified IntPredicateLiteral as IPL
import qualified IntPrimitiveCase as IPC
import qualified IntQuotRem as IQR
import qualified IntShift as IS
import qualified IntShiftLiteral as ISL
import qualified IntTailCall as ITC
import qualified IntToInt64 as ITI64
import Jstg.Ast
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

-- ------------------------------------------------------------------
-- Oracles: the exact pre-B3 formulas, kept here so every new shape
-- must agree with the old verdict on each battery input.
-- ------------------------------------------------------------------

oldHasNoDups :: Eq a => [a] -> Bool
oldHasNoDups xs = length (nub xs) == length xs

oldHasNoDupsShow :: Show a => [a] -> Bool
oldHasNoDupsShow xs = length (nub (map show xs)) == length xs

-- ------------------------------------------------------------------
-- Harness.
-- ------------------------------------------------------------------

type Leg = (String, Bool, Bool)

leg :: String -> Bool -> Leg
leg name ok = (name, ok, False)

refusal :: String -> Bool -> Leg
refusal name ok = (name, ok, True)

-- ------------------------------------------------------------------
-- Batteries.
-- ------------------------------------------------------------------

dupBattery :: [[String]]
dupBattery =
  [ []
  , [""]
  , ["a"]
  , ["a", "a"]
  , ["a", "b", "a"]
  , ["entity", "module", "name", "ns", "unit", "ord"]
  , ["ord", "unit", "module", "entity", "name", "ns", "ord"]
  , ["b7", "b7", "b8"]
  ]

-- Large inputs use known verdicts instead of the quadratic @nub@
-- oracle, so the battery stays fast while still exercising long
-- tails, late duplicates and duplicates at both ends.
largeUniques :: [String]
largeUniques = map show ([1 .. 1500] :: [Int])

largeDupEnd :: [String]
largeDupEnd = largeUniques ++ ["1"]

largeDupBoth :: [String]
largeDupBoth = ["dup"] ++ map show ([2 .. 1500] :: [Int]) ++ ["dup"]

-- ------------------------------------------------------------------
-- Legs: duplicate probes (exported single-pass helpers vs nub).
-- ------------------------------------------------------------------

dupProbes :: [(String, [String] -> Bool)]
dupProbes =
  [ ("Int1632Arithmetic", I1632A.hasNoDupsOn)
  , ("Int1632Predicate", I1632P.hasNoDupsOn)
  , ("Int64Arithmetic", I64A.hasNoDupsOn)
  , ("Int64ArithmeticLiteral", I64AL.hasNoDupsOn)
  , ("Int64Chain", I64C.hasNoDupsOn)
  , ("Int64EqualityCase", I64E.hasNoDupsOn)
  , ("Int64Negate", I64N.hasNoDupsOn)
  , ("Int64OrderCase", I64O.hasNoDupsOn)
  , ("Int64Predicate", I64P.hasNoDupsOn)
  , ("Int64PredicateLiteral", I64PL.hasNoDupsOn)
  , ("Int64Shift", I64S.hasNoDupsOn)
  , ("Int64ShiftLiteral", I64SL.hasNoDupsOn)
  , ("Int64ToInt", I64TI.hasNoDupsOn)
  , ("Int64Word64Cast", I64W.hasNoDupsOn)
  , ("Int8Arithmetic", I8A.hasNoDupsOn)
  , ("Int8Predicate", I8P.hasNoDupsOn)
  , ("IntArithmetic", IA.hasNoDupsOn)
  , ("IntArithmeticLiteral", IAL.hasNoDupsOn)
  , ("IntBit", IB.hasNoDupsOn)
  , ("IntBitLiteral", IBL.hasNoDupsOn)
  , ("IntChain", IC.hasNoDupsOn)
  , ("IntChainThree", IC3.hasNoDupsOn)
  , ("IntComplement", ICo.hasNoDupsOn)
  , ("IntNarrow", INa.hasNoDupsOn)
  , ("IntNegate", INe.hasNoDupsOn)
  , ("IntNonTailCallFrame", INTF.hasNoDupsOn)
  , ("IntOrderCase", IOC.hasNoDupsOn)
  , ("IntPredicate", IP.hasNoDupsOn)
  , ("IntPredicateLiteral", IPL.hasNoDupsOn)
  , ("IntShift", IS.hasNoDupsOn)
  , ("IntShiftLiteral", ISL.hasNoDupsOn)
  , ("IntToInt64", ITI64.hasNoDupsOn)
  ]

dupLegs :: [Leg]
dupLegs =
  [ leg ("hasNoDupsOn agrees with nub oracle in " ++ name)
      (all (\xs -> f xs == oldHasNoDups xs) dupBattery)
  | (name, f) <- dupProbes
  ]
  ++ [ refusal "hasNoDupsOn spots a duplicate key"
         (not (IA.hasNoDupsOn ["entry", "entry_info", "entry"]))
     , leg "hasNoDupsOnShow agrees with nub oracle in IntJoin"
         (all (\xs -> IJ.hasNoDupsOnShow xs == oldHasNoDupsShow xs) identBattery)
     , refusal "hasNoDupsOnShow spots a duplicate show key"
         (not (IJ.hasNoDupsOnShow [caseX, caseX]))
     ]
  ++ [ leg ("hasNoDupsOn accepts 1500 uniques in " ++ name)
         (f largeUniques)
     | (name, f) <- dupProbes
     ]
  ++ [ refusal ("hasNoDupsOn spots a late duplicate in " ++ name)
         (not (f largeDupEnd))
     | (name, f) <- dupProbes
     ]
  ++ [ refusal ("hasNoDupsOn spots duplicates at both ends in " ++ name)
         (not (f largeDupBoth))
     | (name, f) <- dupProbes
     ]
  where
    identBattery =
      [ []
      , [caseX]
      , [caseX, caseY]
      , [caseX, caseX]
      ]

caseX :: AstIdent
caseX = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)

caseY :: AstIdent
caseY = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)

-- ------------------------------------------------------------------
-- Legs: Int64 direct-arithmetic projector (ord + int64 text bounds).
-- ------------------------------------------------------------------

e2eWanted :: WantedWorker
e2eWanted = WantedWorker "main" "Main" "rawSub" "v"

e2eMethod :: String -> MethodSpec
e2eMethod label = MethodSpec "hs/main/Main" label 0 1

e2eDocHash, e2eSourceHash :: String
e2eDocHash = replicate 64 'a'
e2eSourceHash = replicate 64 'b'

i64Local :: String -> String -> JVal
i64Local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

i64Global :: JVal
i64Global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawSub"), ("ns", JStr "v"), ("unit", JStr "main")]

i64Arg :: String -> String -> JVal
i64Arg name ordinal = JObj [("id", i64Local name ordinal), ("reps", JArr [JStr "int64"])]

i64Var :: String -> String -> JVal
i64Var name ordinal = JObj [("var", i64Local name ordinal)]

i64Lit :: String -> JVal
i64Lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int64"), ("value", JStr digits)])]

i64EntryWith :: String -> String -> String -> [JVal] -> JVal
i64EntryWith xOrd yOrd operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", i64Global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [i64Arg "x" xOrd, i64Arg "y" yOrd]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int64"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int64"]), ("update", JStr "reentrant")])]

i64DocWith :: String -> String -> String -> [JVal] -> JVal
i64DocWith xOrd yOrd operation operands =
  JObj [("bindings", JArr [i64EntryWith xOrd yOrd operation operands])]

i64ProjectWith :: String -> String -> String -> String -> [JVal] -> Either String Plan
i64ProjectWith xOrd yOrd label operation operands =
  I64A.projectInt64ArithmeticPlan e2eWanted (e2eMethod label)
    e2eDocHash e2eSourceHash (i64DocWith xOrd yOrd operation operands)

i64Project :: String -> String -> [JVal] -> Either String Plan
i64Project = i64ProjectWith "0" "1"

ordRefusal :: String
ordRefusal = "formal.id: ord is not a canonical bounded JSON integer"

boundsRefusal :: String
boundsRefusal = "operand.lit.value exceeds canonical int64 text bounds"

arithLegs :: [Leg]
arithLegs =
  [ leg "projectInt64ArithmeticPlan admits direct plusInt64# and validates"
      (case i64Project "b7" "plusInt64#" [i64Var "x" "0", i64Var "y" "1"] of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , leg "projectInt64ArithmeticPlan admits a canonical int64 literal"
      (case i64Project "b7" "plusInt64#" [i64Lit "123", i64Var "y" "1"] of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , leg "projectInt64ArithmeticPlan admits a negative int64 literal"
      (case i64Project "b7" "subInt64#" [i64Lit "-456", i64Var "y" "1"] of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , refusal "projectInt64ArithmeticPlan refuses ord 2147483648"
      (i64ProjectWith "2147483648" "1" "b7" "plusInt64#" [i64Var "x" "0", i64Var "y" "1"]
        == Left ordRefusal)
  , refusal "projectInt64ArithmeticPlan refuses ord with leading zero"
      (i64ProjectWith "00" "1" "b7" "plusInt64#" [i64Var "x" "0", i64Var "y" "1"]
        == Left ordRefusal)
  , refusal "projectInt64ArithmeticPlan refuses 11-digit ord"
      (i64ProjectWith "12345678901" "1" "b7" "plusInt64#" [i64Var "x" "0", i64Var "y" "1"]
        == Left ordRefusal)
  , refusal "projectInt64ArithmeticPlan refuses a 21-character int64 literal"
      (i64Project "b7" "plusInt64#" [i64Lit (replicate 21 '9'), i64Var "y" "1"]
        == Left boundsRefusal)
  , refusal "projectInt64ArithmeticPlan refuses a non-digit int64 literal"
      (i64Project "b7" "plusInt64#" [i64Lit "12a", i64Var "y" "1"]
        == Left boundsRefusal)
  , refusal "projectInt64ArithmeticPlan refuses a non-admitted op"
      (i64Project "b7" "plusInt#" [i64Var "x" "0", i64Var "y" "1"]
        == Left "operation is not direct Int64# plusInt64#/subInt64#/timesInt64#: primop plusInt#")
  ]

-- ------------------------------------------------------------------
-- Legs: shift-count literals (fused two-digit pattern pass).
-- ------------------------------------------------------------------

shArg :: String -> String -> String -> JVal
shArg rep name ordinal = JObj [("id", JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)])
  ,("reps", JArr [JStr rep])]

shVar :: String -> String -> JVal
shVar name ordinal = JObj [("var", JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)])]

shCount :: String -> JVal
shCount digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

shEntry :: String -> String -> String -> JVal
shEntry rep operation digits = JObj
  [("binder", JObj [("exported", JBool True), ("id", i64Global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [shArg rep "x" "0"]), ("body", JObj
      [("args", JArr [shVar "x" "0", shCount digits]), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr rep])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr rep]), ("update", JStr "reentrant")])]

shDoc :: String -> String -> String -> JVal
shDoc rep operation digits = JObj [("bindings", JArr [shEntry rep operation digits])]

shProject64 :: String -> Either String Plan
shProject64 digits = I64SL.projectInt64ShiftLiteralPlan e2eWanted
  (MethodRef "hs/main/Main" "b7") e2eDocHash e2eSourceHash
  (shDoc "int64" "uncheckedIShiftL64#" digits)

shProjectWord :: String -> Either String Plan
shProjectWord digits = ISL.projectIntShiftLiteralPlan e2eWanted
  (MethodRef "hs/main/Main" "b7") e2eDocHash e2eSourceHash
  (shDoc "int" "uncheckedIShiftL#" digits)

countRefusal :: String
countRefusal = "shift count is not canonical bounded ASCII decimal"

rangeRefusal :: String
rangeRefusal = "shift count is outside0..63"

shiftLegs :: [Leg]
shiftLegs =
  [ leg "Int64ShiftLiteral admits count 63 and validates"
      (case shProject64 "63" of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , leg "Int64ShiftLiteral admits count 0"
      (case shProject64 "0" of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , refusal "Int64ShiftLiteral refuses count 64 as out of range"
      (shProject64 "64" == Left rangeRefusal)
  , refusal "Int64ShiftLiteral refuses non-digit count"
      (shProject64 "6x" == Left countRefusal)
  , refusal "Int64ShiftLiteral refuses leading-zero count"
      (shProject64 "007" == Left countRefusal)
  , refusal "Int64ShiftLiteral refuses three-digit count"
      (shProject64 "123" == Left countRefusal)
  , leg "IntShiftLiteral admits count 63 and validates"
      (case shProjectWord "63" of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , refusal "IntShiftLiteral refuses count 64 as out of range"
      (shProjectWord "64" == Left rangeRefusal)
  , refusal "IntShiftLiteral refuses non-digit count"
      (shProjectWord "6x" == Left countRefusal)
  , refusal "IntShiftLiteral refuses three-digit count"
      (shProjectWord "123" == Left countRefusal)
  ]

-- ------------------------------------------------------------------
-- Legs: method/bank label discrimination on AstDoc lanes.
-- A bad label refuses with the label error before touching the
-- document; a good label proceeds to the follow-on document error.
-- ------------------------------------------------------------------

emptyDoc :: AstDoc
emptyDoc = AstDoc "2.2-draft" "main" "Main" [] [] [] [] []

labelMethod :: String -> MethodSpec
labelMethod = e2eMethod

noResolve :: AstIdent -> Either String TargetBinding
noResolve _ = Left "unreached"

quotRemLegs :: [Leg]
quotRemLegs =
  [ refusal "Int64QuotRem refuses a non-canonical method label"
      (I64QR.projectInt64QuotRemPlan e2eWanted (labelMethod "b2147483648")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method must be canonical b<label>")
  , refusal "Int64QuotRem refuses a leading-zero method label"
      (I64QR.projectInt64QuotRemPlan e2eWanted (labelMethod "b00")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method must be canonical b<label>")
  , refusal "Int64QuotRem refuses a non-digit method label"
      (I64QR.projectInt64QuotRemPlan e2eWanted (labelMethod "bx")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method must be canonical b<label>")
  , leg "Int64QuotRem passes a canonical label to worker selection"
      (I64QR.projectInt64QuotRemPlan e2eWanted (labelMethod "b7")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , leg "Int64QuotRem passes boundary label 2147483647"
      (I64QR.projectInt64QuotRemPlan e2eWanted (labelMethod "b2147483647")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , leg "Int64QuotRem passes boundary label b0"
      (I64QR.projectInt64QuotRemPlan e2eWanted (labelMethod "b0")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , refusal "IntQuotRem refuses a non-canonical method label"
      (IQR.projectIntQuotRemPlan e2eWanted (labelMethod "b2147483648")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method must be canonical b<label>")
  , leg "IntQuotRem passes a canonical label to worker selection"
      (IQR.projectIntQuotRemPlan e2eWanted (labelMethod "b7")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , refusal "IntPrimitiveCase refuses a non-canonical method label"
      (IPC.projectIntPrimitiveCasePlan e2eWanted (labelMethod "b2147483648")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method must be canonical b<label>")
  , leg "IntPrimitiveCase passes a canonical label to worker selection"
      (IPC.projectIntPrimitiveCasePlan e2eWanted (labelMethod "b2147483647")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , refusal "IntJoin refuses a non-canonical method label"
      (IJ.projectIntJoinPlan e2eWanted (labelMethod "b00")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method must be canonical b<label>")
  , leg "IntJoin passes a canonical label to worker selection"
      (IJ.projectIntJoinPlan e2eWanted (labelMethod "b7")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , refusal "IntNonTailCallFrame refuses a non-canonical method label"
      (INTF.projectIntNonTailCallFrame e2eWanted (labelMethod "b2147483648")
        e2eDocHash e2eSourceHash noResolve emptyDoc
        == Left "method must be canonical b<label>")
  , leg "IntNonTailCallFrame passes a canonical label to shape matching"
      (INTF.projectIntNonTailCallFrame e2eWanted (labelMethod "b7")
        e2eDocHash e2eSourceHash noResolve emptyDoc
        == Left "complete top-level identity is absent")
  , refusal "IntTailCall refuses a non-canonical bank label"
      (ITC.projectIntTailCallPlan e2eWanted (labelMethod "b2147483648")
        e2eDocHash e2eSourceHash noResolve emptyDoc
        == Left "caller method needs canonical b<label> and fixed banks (0,1)")
  , refusal "IntTailCall refuses a leading-zero bank label"
      (ITC.projectIntTailCallPlan e2eWanted (labelMethod "b01")
        e2eDocHash e2eSourceHash noResolve emptyDoc
        == Left "caller method needs canonical b<label> and fixed banks (0,1)")
  , leg "IntTailCall passes a canonical label to top selection"
      (ITC.projectIntTailCallPlan e2eWanted (labelMethod "b7")
        e2eDocHash e2eSourceHash noResolve emptyDoc
        == Left "selected top binding is absent")
  , leg "IntTailCall passes boundary label 2147483647"
      (ITC.projectIntTailCallPlan e2eWanted (labelMethod "b2147483647")
        e2eDocHash e2eSourceHash noResolve emptyDoc
        == Left "selected top binding is absent")
  ]

caseLabelLegs :: [Leg]
caseLabelLegs =
  [ refusal "Int64CaseTree refuses a non-canonical method label"
      (I64CT.projectInt64CaseTreePlan e2eWanted (labelMethod "b2147483648")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method name must be canonical b<label>")
  , leg "Int64CaseTree passes a canonical label to worker selection"
      (I64CT.projectInt64CaseTreePlan e2eWanted (labelMethod "b7")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , refusal "IntCaseTree refuses a non-canonical method label"
      (ICT.projectIntCaseTreePlan e2eWanted (labelMethod "b00")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method name must be canonical b<label>")
  , leg "IntCaseTree passes a canonical label to worker selection"
      (ICT.projectIntCaseTreePlan e2eWanted (labelMethod "b2147483647")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  , refusal "IntBitCaseTree refuses a non-canonical method label"
      (IBCT.projectIntBitCaseTreePlan e2eWanted (labelMethod "b1x")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "method name must be canonical b<label>")
  , leg "IntBitCaseTree passes a canonical label to worker selection"
      (IBCT.projectIntBitCaseTreePlan e2eWanted (labelMethod "b0")
        e2eDocHash e2eSourceHash emptyDoc
        == Left "wanted worker is absent")
  ]

-- ------------------------------------------------------------------
-- Legs: literal text bounds through case-tree checking.
-- ------------------------------------------------------------------

leaf64 :: String -> AstExpr
leaf64 text = AstOp (PrimOp "plusInt64#")
  [AstVar caseX, AstLitArg (NumberLiteral "int64" text)] [AstRep "int64"] Nothing

leafInt :: String -> AstExpr
leafInt text = AstOp (PrimOp "+#")
  [AstVar caseX, AstLitArg (NumberLiteral "int" text)] [AstRep "int"] Nothing

leafBit :: String -> AstExpr
leafBit text = AstOp (PrimOp "andI#")
  [AstVar caseX, AstLitArg (NumberLiteral "int" text)] [AstRep "int"] Nothing

litBoundRefusal :: String
litBoundRefusal = "literal exceeds canonical Int64 text bounds"

litLegs :: [Leg]
litLegs =
  [ leg "Int64CaseTree admits a canonical int64 leaf literal"
      (case I64CT.checkTree [caseX, caseY] False (I64CT.emptyProgress [caseX, caseY]) (leaf64 "5") of
         Right (I64CT.Leaf code, _) -> code == [OLLoad 2, OLdcLong 5, OLAdd, OLStore 6]
         Right _ -> False
         Left _ -> False)
  , refusal "Int64CaseTree refuses a 21-character int64 literal"
      (case I64CT.checkTree [caseX, caseY] False (I64CT.emptyProgress [caseX, caseY]) (leaf64 (replicate 21 '7')) of
         Left why -> why == litBoundRefusal
         Right _ -> False)
  , refusal "Int64CaseTree refuses a non-digit int64 literal"
      (case I64CT.checkTree [caseX, caseY] False (I64CT.emptyProgress [caseX, caseY]) (leaf64 "5x") of
         Left why -> why == litBoundRefusal
         Right _ -> False)
  , leg "IntCaseTree admits a canonical int leaf literal"
      (case ICT.checkTree [caseX, caseY] False (ICT.emptyProgress [caseX, caseY]) (leafInt "5") of
         Right (ICT.Leaf code, _) -> code == [OLLoad 2, OLdcLong 5, OLAdd, OLStore 6]
         Right _ -> False
         Left _ -> False)
  , refusal "IntCaseTree refuses a 21-character int literal"
      (case ICT.checkTree [caseX, caseY] False (ICT.emptyProgress [caseX, caseY]) (leafInt (replicate 21 '7')) of
         Left why -> why == litBoundRefusal
         Right _ -> False)
  , leg "IntBitCaseTree admits a canonical int leaf literal"
      (case IBCT.checkTree [caseX, caseY] False (IBCT.emptyProgress [caseX, caseY]) (leafBit "5") of
         Right (IBCT.Leaf code, _) -> code == [OLLoad 2, OLdcLong 5, OLAnd, OLStore 6]
         Right _ -> False
         Left _ -> False)
  , refusal "IntBitCaseTree refuses an empty int literal"
      (case IBCT.checkTree [caseX, caseY] False (IBCT.emptyProgress [caseX, caseY]) (leafBit "") of
         Left why -> why == litBoundRefusal
         Right _ -> False)
  ]

-- ------------------------------------------------------------------
-- Legs: admission CCS sets (unchanged B3 contract, still pinned).
-- ------------------------------------------------------------------

ccsLegs :: [Leg]
ccsLegs =
  [ leg "isReentrantCcs still admits the quartet in IntTailCall"
      (ITC.isReentrantCcs "caf" && ITC.isReentrantCcs "singleton"
        && not (ITC.isReentrantCcs "reentrant"))
  , leg "isReentrantCcs still admits the v1.5 pair in IntQuotRem"
      (IQR.isReentrantCcs "current" && IQR.isReentrantCcs "dont-care"
        && not (IQR.isReentrantCcs "singleton"))
  , leg "isReentrantCcs still admits the quartet in Int64CaseTree"
      (I64CT.isReentrantCcs "caf" && I64CT.isReentrantCcs "singleton"
        && not (I64CT.isReentrantCcs "reentrant"))
  , leg "isReentrantCcs still admits the pair in IntNonTailCallShape"
      (INTS.isReentrantCcs "current" && not (INTS.isReentrantCcs "caf"))
  ]

pureLegs :: [Leg]
pureLegs = dupLegs ++ arithLegs ++ shiftLegs ++ quotRemLegs ++ caseLabelLegs ++ litLegs ++ ccsLegs

-- ------------------------------------------------------------------
-- Scaling: best-of-three probe timings on 8x input growth.
-- A linear single pass lands near 8x; a quadratic rescans near 64x.
-- ------------------------------------------------------------------

timeProbe :: ([String] -> Bool) -> [String] -> IO Double
timeProbe f xs = do
  start <- getCPUTime
  _ <- evaluate (f xs)
  end <- getCPUTime
  return (fromIntegral (end - start) / 1000000000.0)

-- Paired rounds: time the small and big inputs back-to-back so both
-- probes in a round observe the same machine contention, then take
-- medians. A plain ratio of best-of minima is unstable here because a
-- quiet window for one size need not coincide with one for the other.
scalingTimings :: IO (Double, Double, Double)
scalingTimings = do
  let small = map show ([1 .. 80000] :: [Int])
      big = map show ([1 .. 640000] :: [Int])
  _ <- timeProbe IA.hasNoDupsOn small
  _ <- timeProbe IA.hasNoDupsOn big
  rounds <- mapM (\_ -> do
    tSmall <- timeProbe IA.hasNoDupsOn small
    tBig <- timeProbe IA.hasNoDupsOn big
    return (tSmall, tBig)) ([1 .. 5] :: [Int])
  let smallMs = median (map fst rounds)
      bigMs = median (map snd rounds)
      ratio = median [b / max s 0.001 | (s, b) <- rounds]
  return (smallMs, bigMs, ratio)
  where
    -- | Total median over a finite sample: empty input maps to 0 and
    -- the middle element is selected by total pattern-matched strict
    -- tail recursion. Replaces the partial @(sort xs !! ...)@.
    median xs = case sort xs of
      [] -> 0
      sorted -> pick sorted (length sorted `div` 2)
      where
        pick [] _ = 0
        pick (y : ys) n
          | n <= 0 = y
          | otherwise = let n' = n - 1 in n' `seq` pick ys n'

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (tSmall, tBig, ratio) <- scalingTimings
  let scalingLeg = leg "hasNoDupsOn scales linearly (8x input growth stays well below quadratic)"
        (ratio < 12.0)
      allLegs = pureLegs ++ [scalingLeg]
  mapM_ (\(name, ok, _) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) allLegs
  let bad = [name | (name, ok, _) <- allLegs, not ok]
      good = length allLegs - length bad
      refusals = length [() | (_, ok, isRef) <- allLegs, isRef, ok]
  unless (null bad) (putStrLn ("failures: " ++ show bad))
  putStrLn ("SCALING smallMs=" ++ show tSmall ++ " bigMs=" ++ show tBig ++ " ratio=" ++ show ratio)
  putStrLn ("B3CHECK pass=" ++ show good ++ " fail=" ++ show (length bad) ++ " refusals=" ++ show refusals)
  if null bad
    then putStrLn ("PerfNativePlanInt64B3Check: " ++ show (length allLegs) ++ " checks passed")
    else exitFailure
