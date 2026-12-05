-- SPDX-License-Identifier: Apache-2.0
-- | B3 native plan Int/Int8/Int16/Int32/Int64 perf check (Batch 135):
-- native Int arithmetic, case-tree and tail-call @O(N log N)@
-- linearization under @native-hs/plan/@.
--
-- Every leg pins the Batch 135 contract: the new single-pass builders
-- (@assemblePlan@ segment concat, @emitTreeD@ difference lists,
-- @ShowS@ frame encoders) and one-pass 'Set' \/ 'Map' probes
-- ('hasNoDupsOn', 'namesMatchSet', 'identityFieldSet', 'SlotEnv',
-- 'SatEnv', 'isReentrantCcs') agree byte-for-byte with the old
-- quadratic implementations (reimplemented here as independent
-- oracles, clearly marked @old*@), valid inputs stay valid, corrupt
-- inputs still refuse, and rendering stays deterministic.
-- Run from the repository root:
--
-- > ghc --make native-hs/plan/PerfNativePlanIntArithB3Check.hs -o /tmp/perf-native-plan-int-arith-b3-check \
-- >   -inative-hs/plan -inative-hs/jstg -inative-hs/driver -inative-hs/codegen
-- > /tmp/perf-native-plan-int-arith-b3-check
module Main (main) where

import Control.Monad (unless)
import Data.List (nub)
import qualified Int1632Arithmetic as I1632A
import qualified Int64Arithmetic as I64A
import qualified Int64CaseTree as I64CT
import qualified Int64Chain as I64C
import qualified Int64EqualityCase as I64E
import qualified Int64QuotRem as I64QR
import qualified Int64ToInt as I64TI
import qualified Int8Arithmetic as I8A
import Int8Predicate ()
import Int1632Predicate ()
import Int64ArithmeticLiteral ()
import Int64Negate ()
import Int64OrderCase ()
import Int64Predicate ()
import qualified Int64PredicateLiteral as I64PL
import Int64Shift ()
import Int64ShiftLiteral ()
import Int64Word64Cast ()
import qualified IntArithmetic as IA
import IntArithmeticLiteral ()
import IntBit ()
import qualified IntBitCaseTree as IBCT
import IntBitLiteral ()
import qualified IntCaseTree as ICT
import qualified IntChain as IC
import qualified IntChainThree as IC3
import IntComplement ()
import qualified IntJoin as IJ
import IntNarrow ()
import IntNegate ()
import IntNonTailCallFrameFamily ()
import qualified IntNonTailCallFrame as INTF
import qualified IntNonTailCallShape as INTS
import qualified IntOrderCase as IOC
import qualified IntPredicate as IP
import IntPredicateLiteral ()
import qualified IntPrimitiveCase as IPC
import qualified IntQuotRem as IQR
import IntShift ()
import IntShiftLiteral ()
import qualified IntTailCall as ITC
import IntToInt64 ()
import Jstg.Ast
import Jstg.Gate (Ident (..))
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (Arg (..), Arith (..), Operand (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

-- ------------------------------------------------------------------
-- Oracles: the exact pre-B3 implementations, kept here so every new
-- shape must agree with the old verdict on each battery input.
-- ------------------------------------------------------------------

oldHasNoDups :: Eq a => [a] -> Bool
oldHasNoDups xs = length (nub xs) == length xs

oldHasNoDupsShow :: Show a => [a] -> Bool
oldHasNoDupsShow xs = length (nub (map show xs)) == length xs

oldNamesMatch :: [String] -> [String] -> Bool
oldNamesMatch want have =
  length want == length have && all (`elem` want) have

oldConcat :: [[a]] -> [a]
oldConcat = foldr (++) []

oldCcs2 :: String -> Bool
oldCcs2 ccs = ccs `elem` ["current", "dont-care"]

oldCcs4 :: String -> Bool
oldCcs4 ccs = ccs `elem` ["current", "dont-care", "caf", "singleton"]

-- | Pre-B3 left-nested tree emitter, mirroring the old @(++)@ body
-- textually: @loads ++ [cmp, branch] ++ no ++ [goto, label] ++ yes ++
-- [join]@.
data OTree = OLeaf [Op] | OBranch Bool [Op] Int OTree OTree

oldEmitTree :: OTree -> [Op]
oldEmitTree (OLeaf code) = code
oldEmitTree (OBranch equality loads index yes no) =
  loads ++ [OLCmp, branch taken]
    ++ oldEmitTree no ++ [OGoto join, OLabel taken [0, 1, 2, 4]]
    ++ oldEmitTree yes ++ [OLabel join [0, 1, 2, 4, 6]]
  where
    taken = "case_taken_" ++ show index
    join = "case_join_" ++ show index
    branch = if equality then OIfeq else OIflt

-- | Pre-B3 wrapper encoder, mirroring the old per-field @(++)@ text.
oldEncodeInfo :: INTF.InfoDescriptor -> String
oldEncodeInfo d =
  "{\"arity\":" ++ show (INTF.idArity d)
    ++ ",\"kind\":\"" ++ INTF.idKind d
    ++ "\",\"refs\":" ++ show (INTF.idRefs d)
    ++ ",\"saved_refs\":" ++ show (INTF.idSavedRefs d)
    ++ ",\"saved_words\":" ++ show (INTF.idSavedWords d)
    ++ ",\"words\":" ++ show (INTF.idWords d) ++ "}"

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

strBattery :: [[String]]
strBattery =
  [ []
  , [""]
  , ["a"]
  , ["a", "a"]
  , ["a", "b", "a"]
  , ["entity", "module", "name", "ns", "unit", "ord"]
  , ["ord", "unit", "module", "entity", "name", "ns", "ord"]
  , ["b7", "b7", "b8"]
  ]

nameBattery :: [([String], [String])]
nameBattery =
  [ (["a", "b"], ["a", "b"])
  , (["a", "b"], ["b", "a"])
  , (["a", "b"], ["a", "a"])
  , (["a"], ["a", "z"])
  , (["a", "m"], ["a"])
  , ([], [])
  , (["l", "type", "value"], ["l", "type", "value"])
  , (["l", "type", "value"], ["l", "type"])
  , (["l", "type", "value"], ["l", "type", "value", "value"])
  ]

segBattery :: [[[Op]]]
segBattery =
  [ []
  , [[]]
  , [[OLAdd]]
  , [[OLLoad 2], [OLAdd, OLStore 6]]
  , [[OLabel "entry" [0, 1]], [OLdcInt 2, OIReturn]]
  , [[OLabel "entry" [0, 1]], [OLLoad 2, OLLoad 4], [OLAdd], [OLStore 6], [OLdcInt 2, OIReturn]]
  ]

ccsBattery :: [String]
ccsBattery = ["", "current", "dont-care", "caf", "singleton", "reentrant", "Current"]

treeCases :: ([Op] -> t) -> (Bool -> [Op] -> Int -> t -> t -> t) -> [t]
treeCases leaf branch =
  [ leaf []
  , leaf [OLAdd]
  , branch False [OLLoad 2] 0 (leaf [OLAdd]) (leaf [OLSub])
  , branch True [OLLoad 2, OLLoad 4] 3
      (branch False [OLCmp] 1 (leaf [OLAdd]) (leaf [OLSub]))
      (leaf [OLdcLong 7])
  ]

sampleIdent :: String -> String -> Ident
sampleIdent name ord = Ident (Just "binding") Nothing (Just name) (Just "v") Nothing (Just ord)

slotBattery :: [([(Ident, Int)], Ident)]
slotBattery =
  [ ([], sampleIdent "x" "0")
  , ([(sampleIdent "x" "0", 2)], sampleIdent "x" "0")
  , ([(sampleIdent "x" "0", 2)], sampleIdent "y" "1")
  , ([(sampleIdent "x" "0", 2), (sampleIdent "y" "1", 4)], sampleIdent "y" "1")
  , ([(sampleIdent "x" "0", 2), (sampleIdent "x" "1", 6)], sampleIdent "x" "1")
  ]

satBattery :: [([(Ident, Arith)], Ident)]
satBattery =
  [ ([], sampleIdent "s" "9")
  , ([(sampleIdent "s" "9", ALeaf (OArg ArgX))], sampleIdent "s" "9")
  , ([(sampleIdent "s" "9", ALeaf (OArg ArgX))], sampleIdent "t" "8")
  , ( [(sampleIdent "s" "9", ALeaf (OArg ArgX)), (sampleIdent "t" "8", ALeaf (OLit "1"))]
    , sampleIdent "t" "8"
    )
  ]

-- ------------------------------------------------------------------
-- Legs: duplicate probes.
-- ------------------------------------------------------------------

dupProbes :: [(String, [String] -> Bool)]
dupProbes =
  [ ("IntArithmetic", IA.hasNoDupsOn)
  , ("Int64Arithmetic", I64A.hasNoDupsOn)
  , ("Int1632Arithmetic", I1632A.hasNoDupsOn)
  , ("Int64Chain", I64C.hasNoDupsOn)
  , ("IntChain", IC.hasNoDupsOn)
  , ("IntChainThree", IC3.hasNoDupsOn)
  , ("IntOrderCase", IOC.hasNoDupsOn)
  , ("IntNonTailCallFrame", INTF.hasNoDupsOn)
  , ("Int64EqualityCase", I64E.hasNoDupsOn)
  , ("Int8Arithmetic", I8A.hasNoDupsOn)
  , ("IntPredicate", IP.hasNoDupsOn)
  , ("Int64ToInt", I64TI.hasNoDupsOn)
  ]

dupLegs :: [Leg]
dupLegs =
  [ leg ("hasNoDupsOn agrees with nub oracle in " ++ name)
      (all (\xs -> f xs == oldHasNoDups xs) strBattery)
  | (name, f) <- dupProbes
  ]
  ++ [ refusal "hasNoDupsOn spots a duplicate key"
         (not (IA.hasNoDupsOn ["entry", "entry_info", "entry"]))
     , leg "hasNoDupsOnShow agrees with nub oracle in IntJoin"
         (all (\xs -> IJ.hasNoDupsOnShow xs == oldHasNoDupsShow xs) identBattery)
     ]
  where
    identBattery =
      [ []
      , [AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)]
      , [ AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
        , AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
        ]
      , [ AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
        , AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
        ]
      ]

-- ------------------------------------------------------------------
-- Legs: key-shape probes.
-- ------------------------------------------------------------------

namesProbes :: [(String, [String] -> [String] -> Bool)]
namesProbes =
  [ ("IntArithmetic", IA.namesMatchSet)
  , ("Int64Arithmetic", I64A.namesMatchSet)
  , ("IntChain", IC.namesMatchSet)
  , ("Int64Chain", I64C.namesMatchSet)
  , ("IntPredicate", IP.namesMatchSet)
  , ("Int64PredicateLiteral", I64PL.namesMatchSet)
  ]

namesLegs :: [Leg]
namesLegs =
  [ leg ("namesMatchSet agrees with elem oracle in " ++ name)
      (all (\(want, have) -> f want have == oldNamesMatch want have) nameBattery)
  | (name, f) <- namesProbes
  ]

-- ------------------------------------------------------------------
-- Legs: single-pass emission.
-- ------------------------------------------------------------------

assembleProbes :: [(String, [[Op]] -> [Op])]
assembleProbes =
  [ ("IntArithmetic", IA.assemblePlan)
  , ("Int64Arithmetic", I64A.assemblePlan)
  , ("IntChain", IC.assemblePlan)
  , ("IntQuotRem", IQR.assemblePlan)
  , ("Int64QuotRem", I64QR.assemblePlan)
  ]

assembleLegs :: [Leg]
assembleLegs =
  [ leg ("assemblePlan agrees with (++) oracle in " ++ name)
      (all (\segs -> f segs == oldConcat segs) segBattery)
  | (name, f) <- assembleProbes
  ]

-- ------------------------------------------------------------------
-- Legs: admission CCS sets.
-- ------------------------------------------------------------------

ccsLegs :: [Leg]
ccsLegs =
  [ leg "isReentrantCcs agrees with 4-set oracle in IntCaseTree"
      (all (\c -> ICT.isReentrantCcs c == oldCcs4 c) ccsBattery)
  , leg "isReentrantCcs agrees with 4-set oracle in IntTailCall"
      (all (\c -> ITC.isReentrantCcs c == oldCcs4 c) ccsBattery)
  , leg "isReentrantCcs agrees with 2-set oracle in IntJoin"
      (all (\c -> IJ.isReentrantCcs c == oldCcs2 c) ccsBattery)
  , leg "isReentrantCcs agrees with 2-set oracle in IntQuotRem"
      (all (\c -> IQR.isReentrantCcs c == oldCcs2 c) ccsBattery)
  , leg "isReentrantCcs agrees with 2-set oracle in IntNonTailCallShape"
      (all (\c -> INTS.isReentrantCcs c == oldCcs2 c) ccsBattery)
  , leg "isReentrantCcs agrees with 2-set oracle in IntPrimitiveCase"
      (all (\c -> IPC.isReentrantCcs c == oldCcs2 c) ccsBattery)
  ]

-- ------------------------------------------------------------------
-- Legs: case-tree difference lists.
-- ------------------------------------------------------------------

treeLegs :: [Leg]
treeLegs =
  [ leg "emitTree agrees with left-nested oracle in IntCaseTree"
      (map ICT.emitTree (treeCases ICT.Leaf ICT.Branch) == map oldEmitTree otrees)
  , leg "emitTree agrees with left-nested oracle in Int64CaseTree"
      (map I64CT.emitTree (treeCases I64CT.Leaf I64CT.Branch) == map oldEmitTree otrees)
  , leg "emitTree agrees with left-nested oracle in IntBitCaseTree"
      (map IBCT.emitTree (treeCases IBCT.Leaf IBCT.Branch) == map oldEmitTree otrees)
  , leg "checkTree admits a direct leaf in IntCaseTree"
      (case ICT.checkTree [caseX, caseY] False (ICT.emptyProgress [caseX, caseY]) leafPlus of
         Right (ICT.Leaf code, _) -> code == [OLLoad 2, OLLoad 4, OLAdd, OLStore 6]
         _ -> False)
  , refusal "checkTree refuses a non-admitted leaf op in IntCaseTree"
      (case ICT.checkTree [caseX, caseY] False (ICT.emptyProgress [caseX, caseY]) leafBad of
         Left why -> not (null why)
         Right _ -> False)
  ]
  where
    otrees = treeCases OLeaf OBranch
    caseX = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
    caseY = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
    leafPlus = AstOp (PrimOp "+#") [AstVar caseX, AstVar caseY] [AstRep "int"] Nothing
    leafBad = AstOp (PrimOp "quotInt#") [AstVar caseX, AstVar caseY] [AstRep "int"] Nothing

-- ------------------------------------------------------------------
-- Legs: slot and sat environments.
-- ------------------------------------------------------------------

envLegs :: [Leg]
envLegs =
  [ leg "SlotEnv lookup agrees with assoc lookup in IntChain"
      (all (\(pairs, probe) -> IC.slotEnvLookup probe (IC.slotEnvFrom pairs) == lookup probe pairs) slotBattery)
  , leg "SlotEnv lookup agrees with assoc lookup in Int64Chain"
      (all (\(pairs, probe) -> I64C.slotEnvLookup probe (I64C.slotEnvFrom pairs) == lookup probe pairs) slotBattery)
  , leg "SlotEnv lookup agrees with assoc lookup in IntChainThree"
      (all (\(pairs, probe) -> IC3.slotEnvLookup probe (IC3.slotEnvFrom pairs) == lookup probe pairs) slotBattery)
  , leg "SlotEnv insert then lookup round-trips in IntChain"
      (IC.slotEnvLookup (sampleIdent "z" "2") (IC.slotEnvInsert (sampleIdent "z" "2") 8 (IC.slotEnvFrom [] :: IC.Environment)) == Just 8)
  , leg "SatEnv lookup agrees with assoc lookup in IntOrderCase"
      (all (\(pairs, probe) -> IOC.satEnvLookup probe (foldr (uncurry IOC.satEnvInsert) IOC.satEnvEmpty pairs) == lookup probe pairs) satBattery)
  , leg "SatEnv member agrees with elem scan in IntOrderCase"
      (all (\(pairs, probe) -> IOC.satEnvMember probe (foldr (uncurry IOC.satEnvInsert) IOC.satEnvEmpty pairs) == (probe `elem` map fst pairs)) satBattery)
  ]

-- ------------------------------------------------------------------
-- Legs: frame ShowS encoders and strict descriptor decodes.
-- ------------------------------------------------------------------

frameLegs :: [Leg]
frameLegs =
  [ leg "encodeInfoDescriptorBuilder agrees with (++) oracle"
      (all (\d -> INTF.encodeInfoDescriptorBuilder d "" == oldEncodeInfo d
        && INTF.encodeInfoDescriptor d == oldEncodeInfo d) infoBattery)
  , leg "decodeInfoDescriptor admits a valid descriptor"
      (case INTF.decodeInfoDescriptor "t" (descriptorObj "FUNCTION" "2" "1" "0" "1" "0") of
         Right d -> INTF.idArity d == 2 && INTF.idKind d == "FUNCTION" && INTF.idRefs d == 0
         _ -> False)
  , refusal "decodeInfoDescriptor refuses a duplicated key"
      (case INTF.decodeInfoDescriptor "t" (JObj [("arity", JNum "2"), ("arity", JNum "2")]) of
         Left why -> not (null why)
         Right _ -> False)
  , refusal "decodeInfoDescriptor refuses an out-of-range count"
      (case INTF.decodeInfoDescriptor "t" (descriptorObj "FUNCTION" "65" "1" "0" "1" "0") of
         Left why -> not (null why)
         Right _ -> False)
  , refusal "decodeInfoDescriptor refuses an unknown kind"
      (case INTF.decodeInfoDescriptor "t" (descriptorObj "BOGUS" "2" "1" "0" "1" "0") of
         Left why -> not (null why)
         Right _ -> False)
  ]
  where
    infoBattery =
      [ INTF.InfoDescriptor "FUNCTION" 2 1 0 1 0
      , INTF.InfoDescriptor "RETURN_POINT" 0 1 1 0 1
      , INTF.InfoDescriptor "FUNCTION" 64 64 64 64 64
      ]
    descriptorObj kind arity wordCount refs savedWords savedRefs = JObj
      [ ("arity", JNum arity)
      , ("kind", JStr kind)
      , ("refs", JNum refs)
      , ("saved_refs", JNum savedRefs)
      , ("saved_words", JNum savedWords)
      , ("words", JNum wordCount)
      ]

-- ------------------------------------------------------------------
-- Legs: end-to-end projector pins on the direct Int# lane.
-- ------------------------------------------------------------------

e2eWanted :: WantedWorker
e2eWanted = WantedWorker "main" "Main" "rawSub" "v"

e2eMethod :: MethodSpec
e2eMethod = MethodSpec "hs/main/Main" "b7" 0 1

e2eDocHash, e2eSourceHash :: String
e2eDocHash = replicate 64 'a'
e2eSourceHash = replicate 64 'b'

e2eLocal :: String -> String -> JVal
e2eLocal name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

e2eGlobal :: JVal
e2eGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawSub"), ("ns", JStr "v"), ("unit", JStr "main")]

e2eEntry :: String -> [JVal] -> JVal
e2eEntry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", e2eGlobal), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [e2eArg "x" "0", e2eArg "y" "0"]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]
  where
    e2eArg name ordinal = JObj [("id", e2eLocal name ordinal), ("reps", JArr [JStr "int"])]

e2eDoc :: String -> JVal
e2eDoc operation = JObj [("bindings", JArr [e2eEntry operation [e2eVar "x" "0", e2eVar "y" "0"]])]
  where
    e2eVar name ordinal = JObj [("var", e2eLocal name ordinal)]

e2eLegs :: [Leg]
e2eLegs =
  [ leg "projectArithmeticPlan admits direct +# and validates"
      (case IA.projectArithmeticPlan e2eWanted e2eMethod e2eDocHash e2eSourceHash (e2eDoc "+#") of
         Right plan -> validatePlan plan == Right ()
         Left _ -> False)
  , leg "projectArithmeticPlan is deterministic on +#"
      (IA.projectArithmeticPlan e2eWanted e2eMethod e2eDocHash e2eSourceHash (e2eDoc "+#")
        == IA.projectArithmeticPlan e2eWanted e2eMethod e2eDocHash e2eSourceHash (e2eDoc "+#"))
  , refusal "projectArithmeticPlan refuses a duplicated object key"
      (case IA.projectArithmeticPlan e2eWanted e2eMethod e2eDocHash e2eSourceHash dupDoc of
         Left why -> not (null why)
         Right _ -> False)
  , refusal "projectArithmeticPlan refuses a non-admitted op"
      (case IA.projectArithmeticPlan e2eWanted e2eMethod e2eDocHash e2eSourceHash (e2eDoc "and#") of
         Left why -> not (null why)
         Right _ -> False)
  ]
  where
    dupDoc = JObj [("bindings", JArr [dupEntry])]
    dupEntry = JObj
      [ ("binder", JObj [("exported", JBool True), ("id", e2eGlobal), ("id", e2eGlobal), ("reps", JArr [JStr "lifted"])])
      , ("rhs", JObj [("kind", JStr "closure")])
      ]

allLegs :: [Leg]
allLegs =
  dupLegs ++ namesLegs ++ assembleLegs ++ ccsLegs ++ treeLegs ++ envLegs ++ frameLegs ++ e2eLegs

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok, _) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) allLegs
  let bad = [name | (name, ok, _) <- allLegs, not ok]
      good = length allLegs - length bad
      refusals = length [() | (_, ok, isRef) <- allLegs, isRef, ok]
  unless (null bad) (putStrLn ("failures: " ++ show bad))
  putStrLn ("B3CHECK pass=" ++ show good ++ " fail=" ++ show (length bad) ++ " refusals=" ++ show refusals)
  if null bad
    then putStrLn ("PerfNativePlanIntArithB3Check: " ++ show (length allLegs) ++ " checks passed")
    else exitFailure
