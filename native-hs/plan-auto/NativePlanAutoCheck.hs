-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure controls, NOT frontend/native/JAR qualification. Documents
-- below deliberately omit the full schema/semantic prerequisite; they expose
-- just the consumed header/top identities. Valid plans use the real lowerer
-- and validator. No fixture/oracle is changed and no replay I/O is simulated.
module Main (main) where

import Jstg.Gate (Ident (..), readIdent)
import Jstg.Json (JVal (..))
import NativePlanAuto
import PlanAdmission (MethodSpec (..))
import PlanLower
import PlanModel
import PlanRoute (LaneVerdict (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

expected :: ExpectedBindings
expected = ExpectedBindings "Main" (replicate 64 'a') (replicate 64 'b')

identity :: String -> Maybe String -> JVal
identity name ordinal = JObj ([("entity",JStr "binding"),("unit",JStr "main"),
  ("module",JStr "Main"),("name",JStr name),("ns",JStr "v")]
  ++ maybe [] (\n -> [("ord",JNum n)]) ordinal)

first, second :: JVal
first = identity "first worker with spaces" Nothing
second = identity "second\"\\worker" (Just "0")

ident :: JVal -> Ident
ident value = either error id (readIdent "test" value)

worker :: JVal -> WorkerIdent
worker value = let i = ident value in WorkerIdent (get identUnit i) (get identModule i)
  (get identName i) (get identNs i)
  where get accessor i = maybe (error "missing test identity") id (accessor i)

method :: Int -> MethodSpec
method n = MethodSpec "hs/main/Main" ("b" ++ show n) 0 1

row :: JVal -> Int -> JVal
row value n = JObj [("worker",value),("owner",JStr "hs/main/Main"),
  ("method",JStr ("b" ++ show n)),("bank_x",JNum "0"),("bank_y",JNum "1"),
  ("class",JStr "hs/main/Main.class")]

record :: [JVal] -> JVal
record rows = JObj [("plan_targets_v",JNum "1"),("entry_doc",JStr "Main"),
  ("doc_sha256",JStr (expDocSha expected)),("targets",JArr rows)]

marker :: JVal
marker = JObj [("plan_targets_v",JNum "1"),("entry_doc",JStr "Main"),
  ("doc_sha256",JStr (expDocSha expected)),("outside_auto_budget",JBool True)]

document :: [JVal] -> JVal
document values = JObj [("module",JObj [("name",JStr "Main"),("unit",JStr "main")]),
  ("bindings",JArr [JObj [("binder",JObj [("id",value)]),("rhs",JObj [])] | value <- values])]

baseRecord, baseDoc :: JVal
baseRecord = record [row first 7]
baseDoc = document [first]

plan :: JVal -> Int -> Plan
plan value n = either error id (lowerMvpWorker (MvpSpec (worker value)
  (MethodRef "hs/main/Main" ("b" ++ show n)) (expDocSha expected) (expSrcSha expected)
  0 1 (OArg ArgX,OArg ArgY) (ASub ax ay) (AMul ax ay)))
  where ax = ALeaf (OArg ArgX); ay = ALeaf (OArg ArgY)

tuple :: JVal -> Int -> LaneVerdict -> (Ident,MethodSpec,LaneVerdict)
tuple value n verdict = (ident value,method n,verdict)

run :: ExpectedBindings -> JVal -> JVal -> [(Ident,MethodSpec,LaneVerdict)] -> AutoDecision
run expB doc raw classified = case decodeTargetRecord expB raw of
  Left why -> RefuseAuto (BadRecord why)
  Right decoded -> decideAuto expB doc decoded classified

put :: String -> JVal -> JVal -> JVal
put name value (JObj fields) = JObj ((name,value) : filter ((/= name) . fst) fields)
put _ _ _ = error "put expects object"

dropKey :: String -> JVal -> JVal
dropKey name (JObj fields) = JObj (filter ((/= name) . fst) fields)
dropKey _ _ = error "drop expects object"

duplicate :: String -> JVal -> JVal -> JVal
duplicate name value (JObj fields) = JObj ((name,value):fields)
duplicate _ _ _ = error "duplicate expects object"

mapRow :: (JVal -> JVal) -> JVal
mapRow change = record [change (row first 7)]

mapWorker :: (JVal -> JVal) -> JVal
mapWorker change = mapRow (put "worker" (change first))

reverseKeys :: JVal -> JVal
reverseKeys (JObj fields) = JObj [(k,reverseKeys v) | (k,v) <- reverse fields]
reverseKeys (JArr values) = JArr (map reverseKeys values)
reverseKeys value = value

isDecodeRefused :: JVal -> Bool
isDecodeRefused raw = case decodeTargetRecord expected raw of Left _ -> True; Right _ -> False

isRefused :: AutoDecision -> Bool
isRefused (RefuseAuto _) = True
isRefused _ = False

positiveChecks :: [(String,Bool)]
positiveChecks =
  [("zero recorded",run expected baseDoc (record []) [] == KeepOrdinary NoEligible)
  ,("unsupported",run expected baseDoc baseRecord [tuple first 7 OutsideNativeIR] == KeepOrdinary NoEligible)
  ,("one valid",run expected baseDoc baseRecord [tuple first 7 (UniqueAdmitted (plan first 7))]
      == RecompileOne (worker first) (plan first 7))
  ,("two eligible",run expected (document [first,second]) (record [row first 7,row second 8])
      [tuple first 7 (UniqueAdmitted (plan first 7)),tuple second 8 (UniqueAdmitted (plan second 8))]
      == KeepOrdinary (MultipleEligible [worker first,worker second]))
  ,("one plus unsupported",run expected (document [first,second]) (record [row first 7,row second 8])
      [tuple second 8 OutsideNativeIR,tuple first 7 (UniqueAdmitted (plan first 7))]
      == RecompileOne (worker first) (plan first 7))
  ,("one plus native limit refusal",run expected (document [first,second]) (record [row first 7,row second 8])
      [tuple first 7 (UniqueAdmitted (plan first 7)),tuple second 8 LaneLowerRefused]
      == RecompileOne (worker first) (plan first 7))
  ,("native limit preserves ordinary",run expected baseDoc baseRecord [tuple first 7 LaneLowerRefused]
      == KeepOrdinary OutsideNativeLimits)
  ,("native limits plus unsupported",run expected (document [first,second]) (record [row first 7,row second 8])
      [tuple first 7 LaneLowerRefused,tuple second 8 OutsideNativeIR] == KeepOrdinary OutsideNativeLimits)
  ,("explicit budget marker",run expected baseDoc marker [] == KeepOrdinary OutOfBudget)
  ,("key order irrelevant",run expected (reverseKeys baseDoc) (reverseKeys baseRecord)
      [tuple first 7 (UniqueAdmitted (plan first 7))] == RecompileOne (worker first) (plan first 7))
  ,("unrecorded document worker is scoped out",run expected (document [first,second]) baseRecord
      [tuple first 7 OutsideNativeIR] == KeepOrdinary NoEligible)
  ,("ordinal retained",run expected (document [second]) (record [row second 8])
      [tuple second 8 (UniqueAdmitted (plan second 8))] == RecompileOne (worker second) (plan second 8))
  ,("targetRows actual methods",case decodeTargetRecord expected (record [row second 8,row first 7]) of
      Right decoded -> let rs = targetRows decoded in length rs == 2
        && map (\(i,m) -> (i,msOwner m,msName m,msBankX m,msBankY m)) rs
          == [(ident second,"hs/main/Main","b8",0,1),(ident first,"hs/main/Main","b7",0,1)]
      Left _ -> False)
  ,("bind group",run expected grouped baseRecord [tuple first 7 OutsideNativeIR] == KeepOrdinary NoEligible)
  ,("string item excluded",run expected withString baseRecord [tuple first 7 OutsideNativeIR] == KeepOrdinary NoEligible)
  ,("1024 exact rows",case decodeTargetRecord expected (record
      [row (identity ("worker" ++ show n) Nothing) n | n <- [0..1023]]) of
      Right decoded -> length (targetRows decoded) == 1024
      Left _ -> False)
  ,("distinct full ordinals stay distinct",run expected (document [ordinal0,ordinal1])
      (record [row ordinal0 7,row ordinal1 8])
      [tuple ordinal0 7 OutsideNativeIR,tuple ordinal1 8 OutsideNativeIR] == KeepOrdinary NoEligible)
  ,("independent recorded archive entry",run expected baseDoc
      (mapRow (put "class" (JStr "archive/encoded/ActualClass.class")))
      [tuple first 7 (UniqueAdmitted (plan first 7))] == RecompileOne (worker first) (plan first 7))
  ,("owner not guessed from document",run expected baseDoc
      (mapRow (put "owner" (JStr "hs/encoded/ActualOwner") . put "class" (JStr "archive/ActualEntry.class")))
      [(ident first,MethodSpec "hs/encoded/ActualOwner" "b7" 0 1,OutsideNativeIR)] == KeepOrdinary NoEligible)
  ,("targetClasses preserves exact independent entries",case decodeTargetRecord expected (record
      [put "class" (JStr "archive/First Actual.class") (row first 7),
       put "class" (JStr "another/Second$Actual.class") (row second 8)]) of
      Right decoded -> targetClasses decoded ==
        [(ident first,"archive/First Actual.class"),(ident second,"another/Second$Actual.class")]
      Left _ -> False)]
  where
    ordinal0 = identity "internal" (Just "0")
    ordinal1 = identity "internal" (Just "1")
    binding = JObj [("binder",JObj [("id",first)]),("rhs",JObj [])]
    grouped = put "bindings" (JArr [JObj [("kind",JStr "nonRec"),("binds",JArr [binding])]]) baseDoc
    withString = put "bindings" (JArr [JObj [("kind",JStr "string")],binding]) baseDoc

badRecords :: [(String,JVal)]
badRecords =
  [("not object",JArr [])
  ,("version",put "plan_targets_v" (JNum "2") baseRecord)
  ,("version string",put "plan_targets_v" (JStr "1") baseRecord)
  ,("missing version",dropKey "plan_targets_v" baseRecord)
  ,("stale doc",put "doc_sha256" (JStr (replicate 64 'c')) baseRecord)
  ,("wrong entry",put "entry_doc" (JStr "Other") baseRecord)
  ,("extra root field",put "extra" JNull baseRecord)
  ,("duplicate root key",duplicate "targets" (JArr []) baseRecord)
  ,("missing targets",dropKey "targets" baseRecord)
  ,("marker false",put "outside_auto_budget" (JBool False) marker)
  ,("marker plus rows",put "targets" (JArr []) marker)
  ,("marker stale sha",put "doc_sha256" (JStr (replicate 64 'c')) marker)
  ,("marker wrong entry",put "entry_doc" (JStr "Other") marker)
  ,("1025 rows",record [row (identity (show n) Nothing) n | n <- [0..1024]])
  ,("duplicate identity",record [row first 7,row first 8])
  ,("duplicate target",record [row first 7,row second 7])
  ,("row not object",record [JNull])
  ,("extra row field",mapRow (put "extra" JNull))
  ,("missing class",mapRow (dropKey "class"))
  ,("class is not archive entry",mapRow (put "class" (JStr "hs/main/Main")))
  ,("class parent traversal",mapRow (put "class" (JStr "../Other.class")))
  ,("class absolute",mapRow (put "class" (JStr "/Other.class")))
  ,("dotted owner",mapRow (put "owner" (JStr "hs/main/A.B")))
  ,("bank x nonzero",mapRow (put "bank_x" (JNum "1")))
  ,("bank y zero",mapRow (put "bank_y" (JNum "0")))
  ,("bank textual",mapRow (put "bank_x" (JStr "0")))
  ,("method not label",mapRow (put "method" (JStr "main")))
  ,("label leading zero",mapRow (put "method" (JStr "b01")))
  ,("negative label",mapRow (put "method" (JStr "b-1")))
  ,("label out of range",mapRow (put "method" (JStr "b2147483648")))
  ,("identity extra parent",mapWorker (put "parent" (JStr "ignored")))
  ,("duplicate identity key",mapWorker (duplicate "name" (JStr "decoy")))
  ,("identity local",mapWorker (dropKey "unit" . dropKey "module"))
  ,("identity missing unit",mapWorker (dropKey "unit"))
  ,("identity wrong entity",mapWorker (put "entity" (JStr "tycon")))
  ,("identity wrong namespace",mapWorker (put "ns" (JStr "t")))
  ,("identity empty name",mapWorker (put "name" (JStr "")))
  ,("ordinal string",mapWorker (put "ord" (JStr "0")))
  ,("ordinal negative",mapWorker (put "ord" (JNum "-1")))
  ,("ordinal leading zero",mapWorker (put "ord" (JNum "01")))
  ,("ordinal too large",mapWorker (put "ord" (JNum "2147483648")))]

decisionChecks :: [(String,Bool)]
decisionChecks =
  [("ghost",run expected baseDoc (record [row second 8]) [tuple second 8 OutsideNativeIR]
      == RefuseAuto (BadRecord (GhostRow (worker second))))
  ,("ordinal ghost",isRefused (run expected baseDoc (record [row (identity "first worker with spaces" (Just "0")) 7])
      [tuple (identity "first worker with spaces" (Just "0")) 7 OutsideNativeIR]))
  ,("declaring module mismatch",isRefused (run expected (put "module"
      (JObj [("name",JStr "Other"),("unit",JStr "main")]) baseDoc) baseRecord [tuple first 7 OutsideNativeIR]))
  ,("missing tuple",isRefused (run expected baseDoc baseRecord []))
  ,("extra tuple",isRefused (run expected baseDoc baseRecord [tuple first 7 OutsideNativeIR,tuple second 8 OutsideNativeIR]))
  ,("duplicate tuple",isRefused (run expected (document [first,second]) (record [row first 7,row second 8])
      [tuple first 7 OutsideNativeIR,tuple first 7 OutsideNativeIR]))
  ,("tuple wrong full identity",isRefused (run expected baseDoc baseRecord [tuple second 7 OutsideNativeIR]))
  ,("tuple wrong method",isRefused (run expected baseDoc baseRecord [tuple first 8 OutsideNativeIR]))
  ,("tuple wrong banks",isRefused (run expected baseDoc baseRecord [(ident first,(method 7) {msBankY=0},OutsideNativeIR)]))
  ,("router ambiguity",run expected baseDoc baseRecord [tuple first 7 AmbiguousLanes]
      == RefuseAuto (RouterAmbiguous (worker first)))
  ,("ambiguity not hidden by valid plan",isRefused (run expected (document [first,second]) (record [row first 7,row second 8])
      [tuple first 7 (UniqueAdmitted (plan first 7)),tuple second 8 AmbiguousLanes]))
  ,("budget tuple forbidden",isRefused (run expected baseDoc marker [tuple first 7 OutsideNativeIR]))
  ,("duplicate original binder",isRefused (run expected (document [first,first]) baseRecord [tuple first 7 OutsideNativeIR]))
  ,("stale expected source",withDecoded (\decoded -> isRefused (decideAuto
      (expected {expSrcSha=replicate 64 'c'}) baseDoc decoded [tuple first 7 OutsideNativeIR])))
  ,("stale expected doc",withDecoded (\decoded -> decideAuto (expected {expDocSha=replicate 64 'c'})
      baseDoc decoded [tuple first 7 OutsideNativeIR] == RefuseAuto (BadRecord StaleDocSha)))
  ,("marker still checks source expectation",case decodeTargetRecord expected marker of
      Right decoded -> isRefused (decideAuto (expected {expSrcSha=replicate 64 'c'}) baseDoc decoded [])
      Left _ -> False)
  ,("bad expected source hash",case decodeTargetRecord (expected {expSrcSha="bad"}) baseRecord of
      Left UnparseableRecord -> True; _ -> False)
  ,("marker checks original declaring doc",isRefused (run expected
      (put "module" (JObj [("unit",JStr "main"),("name",JStr "Other")]) baseDoc) marker []))]
  ++ [("invalid admitted " ++ name,isRefused (run expected baseDoc baseRecord [tuple first 7 (UniqueAdmitted badPlan)]))
     | (name,badPlan) <-
       [("doc binding",good {pDocHash=replicate 64 'c'}), ("source binding",good {pSrcHash=replicate 64 'c'}),
        ("worker",good {pWorker=worker second}), ("method",good {pMethod=MethodRef "hs/main/Main" "b8"}),
        ("reserved",good {pReserved=[]}), ("missing code",good {pCode=[]}),
        ("slot overlap",good {pSlots=SlotDecl 2 2 TyLong:pSlots good}),
        ("too many instructions",good {pCode=replicate 65 (OLabel "x" [])}),
        ("admission hash",good {pAdmission=(pAdmission good) {aDocHash=replicate 64 'c'}})]]
  where
    good = plan first 7
    withDecoded check = case decodeTargetRecord expected baseRecord of Right decoded -> check decoded; Left _ -> False

main :: IO ()
main = do
  let checks = positiveChecks ++ [("decode " ++ name,isDecodeRefused raw) | (name,raw) <- badRecords]
        ++ decisionChecks
      failures = [name | (name,ok) <- checks, not ok]
  mapM_ (hPutStrLn stderr . ("FAIL " ++)) failures
  if null failures then putStrLn ("NativePlanAutoCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
