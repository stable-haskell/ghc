-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure controls, NOT frontend/native/JAR qualification. Documents
-- below deliberately omit the full schema/semantic prerequisite; they expose
-- just the consumed header/top identities. Valid plans use the real lowerer
-- and validator. No fixture/oracle is changed and no replay I/O is simulated.
module Main (main) where

import qualified Jstg.Ast as Ast
import Jstg.Gate (Ident (..), readIdent)
import Jstg.Json (JVal (..), parseJson)
import NativePlanAuto
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanCollection (pairPlans)
import PlanLower
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorkerDocWithTargets)
import System.Environment (getArgs)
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
  ,("future version",put "plan_targets_v" (JNum "3") baseRecord)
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

-- Target-record schema2 is independent of the unchanged native-plan gates.
record2 :: [JVal] -> JVal
record2 = put "plan_targets_v" (JNum "2") . record

marker2 :: JVal
marker2 = put "plan_targets_v" (JNum "2") marker

fieldIdentity :: String -> String -> JVal
fieldIdentity name parentName = put "parent" (JStr parentName)
  (put "ns" (JStr "f") (identity name Nothing))

fieldA, fieldB, sameA, sameB :: JVal
fieldA = fieldIdentity "fldA" "R"
fieldB = fieldIdentity "fldB" "R"
sameA = fieldIdentity "shared" "A"
sameB = fieldIdentity "shared" "B"

-- Exact identity retained in the qualified pinned boot document:
-- GHC.Internal.IO.FD.jstg.json SHA256
-- 1dc1112036e2816d37d58384bac429abe2889e53178e54242f08c93bc798a24e.
-- This is an identity/header unit model, not a synthetic full-document oracle.
fdField :: JVal
fdField = JObj [("entity",JStr "binding"),("unit",JStr "ghc-internal"),
  ("module",JStr "GHC.Internal.IO.FD"),("name",JStr "fdFD"),
  ("ns",JStr "f"),("parent",JStr "FD")]

fdExpected :: ExpectedBindings
fdExpected = expected {expEntryDoc="GHC.Internal.IO.FD",
  expDocSha="1dc1112036e2816d37d58384bac429abe2889e53178e54242f08c93bc798a24e"}

bindRecord :: ExpectedBindings -> JVal -> JVal
bindRecord expB = put "entry_doc" (JStr (expEntryDoc expB))
  . put "doc_sha256" (JStr (expDocSha expB))

fieldEvidenceChecks :: [(String,Bool)]
fieldEvidenceChecks =
  [("real FD identity empty schema1 record",run fdExpected fdDoc (bindRecord fdExpected (record [])) []
      == KeepOrdinary NoEligible)
  ,("real FD identity schema1 budget",run fdExpected fdDoc (bindRecord fdExpected marker) []
      == KeepOrdinary OutOfBudget)
  ,("real FD identity empty schema2 record",run fdExpected fdDoc (bindRecord fdExpected (record2 [])) []
      == KeepOrdinary NoEligible)
  ,("real FD identity schema2 budget",run fdExpected fdDoc (bindRecord fdExpected marker2) []
      == KeepOrdinary OutOfBudget)]
  where
    fdDoc = put "module" (JObj [("unit",JStr "ghc-internal"),
      ("name",JStr "GHC.Internal.IO.FD")]) (document [fdField])

schema2Checks :: [(String,Bool)]
schema2Checks =
  [("schema2 value compatibility",run expected baseDoc (record2 [row first 7])
      [tuple first 7 (UniqueAdmitted (plan first 7))] == RecompileOne (worker first) (plan first 7))
  ,("schema2 field rows ordinary",run expected (document [fieldA,fieldB]) fieldsRecord [] == KeepOrdinary NoEligible)
  ,("schema2 same name different parent",run expected (document [sameA,sameB])
      (record2 [row sameA 7,row sameB 8]) [] == KeepOrdinary NoEligible)
  ,("schema2 empty parent",run expected (document [emptyParent])
      (record2 [row emptyParent 7]) [] == KeepOrdinary NoEligible)
  ,("schema2 field rows hidden from candidate rows",case decodeTargetRecord expected fieldsRecord of
      Right decoded -> null (targetRows decoded) && null (targetClasses decoded)
      Left _ -> False)
  ,("schema2 mixed exact candidate accessors",case decodeTargetRecord expected mixedRecord of
      Right decoded -> targetRows decoded == [(ident first,method 7)]
        && targetClasses decoded == [(ident first,"archive/Recorded Value.class")]
      Left _ -> False)
  ,("schema2 native candidate plus fields",run expected (document [fieldA,first,fieldB]) mixedRecord
      [tuple first 7 (UniqueAdmitted (plan first 7))] == RecompileOne (worker first) (plan first 7))
  ,("schema2 multiple native candidates plus fields",run expected (document [first,fieldA,second])
      (record2 [row first 7,row fieldA 9,row second 8])
      [tuple first 7 (UniqueAdmitted (plan first 7)),tuple second 8 (UniqueAdmitted (plan second 8))]
      == KeepOrdinary (MultipleEligible [worker first,worker second]))
  ,("schema2 canonical ordinal identities distinct",run expected (document [ordinal0,ordinalMax])
      (record2 [row ordinal0 7,row ordinalMax 8]) [] == KeepOrdinary NoEligible)
  ,("schema2 key order including parent",run expected (reverseKeys (document [sameA,sameB]))
      (reverseKeys (record2 [row sameA 7,row sameB 8])) [] == KeepOrdinary NoEligible)
  ,("schema1 field row still refused",isDecodeRefused (record [row fieldA 7]))
  ,("schema1 non-value row still refused",isDecodeRefused (record [row typeName 7]))
  ,("schema2 field cannot be a classified tuple",isRefused (run expected (document [fieldA])
      (record2 [row fieldA 7]) [tuple fieldA 7 OutsideNativeIR]))
  ,("schema2 field cannot smuggle an admitted plan",isRefused (run expected (document [fieldA])
      (record2 [row fieldA 7]) [tuple fieldA 7 (UniqueAdmitted (plan first 7))]))
  ,("schema2 missing candidate tuple",isRefused (run expected (document [fieldA,first]) mixedRecord []))
  ,("schema2 field ghost",isRefused (run expected baseDoc (record2 [row fieldA 7]) []))
  ,("schema2 parent ghost",isRefused (run expected (document [sameA]) (record2 [row sameB 7]) []))
  ,("schema2 ordinal ghost",isRefused (run expected (document [ordinal0]) (record2 [row ordinalMax 7]) []))
  ,("schema2 namespace ghost",isRefused (run expected (document [sameA])
      (record2 [row (identity "shared" Nothing) 7]) [tuple (identity "shared" Nothing) 7 OutsideNativeIR]))
  ,("schema2 duplicate field row",decodeTargetRecord expected (record2 [row sameA 7,row sameA 8]) == Left DuplicateRows)
  ,("schema2 duplicate method across distinct parents",decodeTargetRecord expected
      (record2 [row sameA 7,row sameB 7]) == Left DuplicateRows)
  ,("schema2 duplicate original field",isRefused (run expected (document [sameA,sameA]) (record2 []) []))
  ,("schema2 duplicate original field even under budget",isRefused (run expected (document [sameA,sameA]) marker2 []))
  ,("schema2 unrecorded parent still checked",isRefused (run expected (document [dropKey "parent" fieldA]) (record2 []) []))
  ,("schema2 wrong original parent type",isRefused (run expected (document [put "parent" JNull fieldA]) marker2 []))
  ,("schema2 duplicate original parent key",isRefused (run expected
      (document [duplicate "parent" (JStr "R") fieldA]) (record2 []) []))
  ,("schema2 1024 fields within the row bound",case decodeTargetRecord expected (record2
      [row (fieldIdentity ("field" ++ show n) "R") n | n <- [0..1023]]) of
      Right decoded -> null (targetRows decoded) && null (targetClasses decoded)
      Left _ -> False)
  ,("schema2 1025 fields refused",isDecodeRefused (record2
      [row (fieldIdentity ("field" ++ show n) "R") n | n <- [0..1024]]))
  ,("schema2 outside candidate banks still checked",isDecodeRefused
      (record2 [put "bank_x" (JNum "1") (row fieldA 7)]))
  ,("schema2 outside candidate class still checked",isDecodeRefused
      (record2 [put "class" (JStr "../Bad.class") (row fieldA 7)]))
  ,("schema2 outside candidate method still checked",isDecodeRefused
      (record2 [put "method" (JStr "b01") (row fieldA 7)]))]
  ++ [("schema2 namespace " ++ ns,run expected (document [value]) (record2 [row value 7]) [] == KeepOrdinary NoEligible)
     | ns <- ["d","t","tv"], let value = put "ns" (JStr ns) (identity "other" Nothing)]
  ++ [("schema2 malformed field " ++ name,isDecodeRefused (record2 [row value 7]))
     | (name,value) <-
       [("missing parent",dropKey "parent" fieldA),("null parent",put "parent" JNull fieldA),
        ("numeric parent",put "parent" (JNum "0") fieldA),
        ("duplicate parent",duplicate "parent" (JStr "R") fieldA),
        ("extra field",put "extra" JNull fieldA),
        ("unknown namespace",put "ns" (JStr "unknown") fieldA),
        ("parent on value",put "parent" (JStr "R") first),
        ("parent on type",put "parent" (JStr "R") typeName),
        ("local field",dropKey "module" fieldA),
        ("nonbinding entity",put "entity" (JStr "constructor") fieldA)]]
  ++ [("schema2 malformed field ordinal " ++ name,isDecodeRefused
      (record2 [row (put "ord" value fieldA) 7]))
     | (name,value) <- [("string",JStr "0"),("negative",JNum "-1"),("leading zero",JNum "01"),
         ("positive sign",JNum "+0"),("out of range",JNum "2147483648"),("non-ASCII",JNum "٠")]]
  where
    emptyParent = fieldIdentity "empty" ""
    typeName = put "ns" (JStr "t") (identity "T" Nothing)
    ordinal0 = put "ord" (JNum "0") sameA
    ordinalMax = put "ord" (JNum "2147483647") sameA
    fieldsRecord = record2 [row fieldA 8,row fieldB 9]
    mixedRecord = record2 [row fieldA 8,
      put "class" (JStr "archive/Recorded Value.class") (row first 7),row fieldB 9]

-- Optional narrow failing-first mode: consume an EXISTING bound, strict-UTF8
-- field-containing document directly, without recompiling or fabricating it.
-- The caller binds its SHA and full validation; these checks exercise identity
-- selection only. Source SHA is a unit assertion and no plan is admitted here.
realFieldChecks :: String -> JVal -> [(String,Bool)]
realFieldChecks docSha doc@(JObj fields) = case lookup "module" fields of
  Just (JObj moduleFields) -> case lookup "name" moduleFields of
    Just (JStr entryName) ->
      let expB = expected {expEntryDoc=entryName,expDocSha=docSha}
          empty = bindRecord expB (record [])
          budget = bindRecord expB marker
       in [("real document contains a parent-aware field",hasField doc)
          ,("real document empty schema1 record",run expB doc empty [] == KeepOrdinary NoEligible)
          ,("real document schema1 budget",run expB doc budget [] == KeepOrdinary OutOfBudget)]
    _ -> [("real document module name",False)]
  _ -> [("real document module",False)]
realFieldChecks _ _ = [("real document object",False)]

hasField :: JVal -> Bool
hasField (JObj fields) = case lookup "bindings" fields of
  Just (JArr groups) -> any groupField groups
  _ -> False
  where
    groupField (JObj groupFields) = case lookup "binds" groupFields of
      Just (JArr binds) -> any bindingField binds
      _ -> bindingField (JObj groupFields)
    groupField _ = False
    bindingField (JObj bindingFields) = case lookup "binder" bindingFields of
      Just (JObj binderFields) -> case lookup "id" binderFields of
        Just (JObj idFields) -> lookup "ns" idFields == Just (JStr "f")
          && case lookup "parent" idFields of Just (JStr _) -> True; _ -> False
        _ -> False
      _ -> False
    bindingField _ = False
hasField _ = False

-- Typed identity models only: these do not claim real producer admission.
-- The old partial-JVal fixtures and all their expectations stay unchanged.
typedDocument :: [JVal] -> Ast.AstDoc
typedDocument values = Ast.AstDoc "2.2-draft" "main" "Main" []
  [Ast.AstString (Ast.AstBinder (toAst (ident value)) [Ast.AstRep "addr"] Nothing) ""
  | value <- values] [] [] []
  where
    toAst i = Ast.AstIdent Ast.BindingEntity (identUnit i) (identModule i)
      (required (identNs i)) (required (identName i)) Nothing (fmap read (identOrd i))
    required = maybe (error "missing test identity") id

runPair :: [JVal] -> JVal -> [(Ident,MethodSpec,LaneVerdict)] -> PairAutoDecision
runPair values raw classified = case decodeTargetRecord expected raw of
  Left why -> ExistingAuto (RefuseAuto (BadRecord why))
  Right decoded -> decideAutoPairDoc expected (typedDocument values) decoded classified

pairChecks :: [(String,Bool)]
pairChecks =
  [("pair zero preserves old",runPair [first] (record []) [] == ExistingAuto (KeepOrdinary NoEligible))
  ,("pair one preserves old",runPair [first] baseRecord [tuple first 7 (UniqueAdmitted (plan first 7))]
      == ExistingAuto (RecompileOne (worker first) (plan first 7)))
  ,("pair two numeric target order",case runPair [first,second] pairRecord pairTuples of
      RecompilePair pair -> pairPlans pair == [plan second 2,plan first 10]
      _ -> False)
  ,("pair reversed classified order",runPair [first,second] pairRecord pairTuples
      == runPair [first,second] pairRecord (reverse pairTuples))
  ,("pair two plus unsupported row",isPair (runPair [first,second,third]
      (record [row first 10,row second 2,row third 11]) (pairTuples ++ [tuple third 11 OutsideNativeIR])))
  ,("pair two plus limit refusal",isPair (runPair [first,second,third]
      (record [row first 10,row second 2,row third 11]) (pairTuples ++ [tuple third 11 LaneLowerRefused])))
  ,("pair three never selects subset",preserves [first,second,third]
      (record [row first 10,row second 2,row third 11])
      (pairTuples ++ [tuple third 11 (UniqueAdmitted (plan third 11))]))
  ,("pair no eligible preserves outside limits",preserves [first] baseRecord [tuple first 7 LaneLowerRefused])
  ,("pair budget preserves old",preserves [first] marker [])
  ,("pair invalid tuple hard refusal",isPairRefused (runPair [first,second] pairRecord
      [tuple first 10 (UniqueAdmitted (plan first 10)),tuple second 3 (UniqueAdmitted (plan second 2))]))
  ,("pair invalid admitted hash hard refusal",isPairRefused (runPair [first,second] pairRecord
      [tuple first 10 (UniqueAdmitted ((plan first 10) {pDocHash=replicate 64 'c'})),
       tuple second 2 (UniqueAdmitted (plan second 2))]))
  ,("pair ambiguous tuple hard refusal",isPairRefused (runPair [first,second] pairRecord
      [tuple first 10 AmbiguousLanes,tuple second 2 (UniqueAdmitted (plan second 2))]))
  ,("pair ghost row hard refusal",isPairRefused (runPair [first] pairRecord pairTuples))
  ,("pair missing tuple hard refusal",isPairRefused (runPair [first,second] pairRecord
      [tuple first 10 (UniqueAdmitted (plan first 10))]))
  ,("pair optional ord absent versus zero cannot alias",preserves [first,shadow]
      (record [row first 10,row shadow 2])
      [tuple first 10 (UniqueAdmitted (plan first 10)),tuple shadow 2 (UniqueAdmitted (plan shadow 2))])
  ,("pair unrecorded ordinal shadow blocks projection",preserves [first,second,shadow] pairRecord pairTuples)
  ,("pair unrelated unrecorded binding allowed",isPair (runPair [first,second,third] pairRecord pairTuples))
  ,("pair cross-module worker with unchanged owner preserves MultipleEligible",
      let values = [first,otherModule]
          raw = record [row first 10,row otherModule 2]
          classified = [tuple first 10 (UniqueAdmitted (plan first 10)),
            tuple otherModule 2 (UniqueAdmitted (plan otherModule 2))]
      in case run expected (document values) raw classified of
        old@(KeepOrdinary (MultipleEligible [_,_])) -> runPair values raw classified == ExistingAuto old
        _ -> False)
  ,("pair different actual classes stays ordinary",preserves [first,second]
      (record [row first 10,put "class" (JStr "archive/Another.class") (row second 2)]) pairTuples)
  ,("pair exact independent recorded class allowed",isPair (runPair [first,second]
      (record [put "class" (JStr "archive/Actual Class.class") (row first 10),
       put "class" (JStr "archive/Actual Class.class") (row second 2)]) pairTuples))
  ,("pair different owners stays ordinary",preserves [first,second]
      (record [row first 10,put "owner" (JStr "hs/other/Class") (row second 2)])
      [tuple first 10 (UniqueAdmitted (plan first 10)),
       (ident second,(method 2) {msOwner="hs/other/Class"},
        UniqueAdmitted ((plan second 2) {pMethod=MethodRef "hs/other/Class" "b2"}))])
  ,("pair valid tail member preserves MultipleEligible",validatePlan tailMember == Right ()
      && preserves [first,second] pairRecord
        [tuple first 10 (UniqueAdmitted tailMember),tuple second 2 (UniqueAdmitted (plan second 2))])
  ,("pair aggregate byte budget preserves MultipleEligible",preserves [huge,second]
      (record [row huge 10,row second 2])
      [tuple huge 10 (UniqueAdmitted (plan huge 10)),tuple second 2 (UniqueAdmitted (plan second 2))])]
  where
    third = identity "third" Nothing
    shadow = identity "first worker with spaces" (Just "0")
    otherModule = put "module" (JStr "Other") first
    huge = identity (replicate 270000 '\\') Nothing
    pairRecord = record [row first 10,row second 2]
    pairTuples = [tuple first 10 (UniqueAdmitted (plan first 10)),
      tuple second 2 (UniqueAdmitted (plan second 2))]
    preserves values raw classified = runPair values raw classified
      == ExistingAuto (run expected (document values) raw classified)
    isPair (RecompilePair _) = True
    isPair _ = False
    isPairRefused (ExistingAuto (RefuseAuto _)) = True
    isPairRefused _ = False
    tailMember = let p = plan first 10
                     target = TargetBinding "binding" "main" "Main" "callee" "v" Nothing Nothing
                       (MethodRef "hs/main/Main" "b99") "hs/main/Main.class"
                 in p {pAdmission=(pAdmission p) {aGate=planGateV15},
                   pCode=take (length (pCode p) - 2) (pCode p)
                     ++ [OALoad 1,OALoad 0,OGetOwnInfo target,OPutNext,OLdcInt 0,OIReturn]}

-- Derived-worker fixtures (temurin-jar GhostRow wave): the GHC
-- worker/wrapper split binds workers such as '$wc' (or a local 'p')
-- NESTED inside their owner, and the JSTG optimizer floats closed
-- local loops to top level under the same spelling (LambdaLiftPass
-- 'floatIdent', i.e. post-opt synthetic methods). The record then
-- carries a top-level '$wc' row while the entry document still binds
-- '$wc' only in a nested position, so exact top-level membership
-- refuses the whole build with 'GhostRow'. The lenient tier below
-- mirrors the existing header-only style; the valid tier further
-- below decodes a fully valid document and classifies through the
-- genuine router, exactly like the driver.
wcTop, mainTop :: JVal
wcTop = identity "$wc" Nothing
mainTop = identity "main" Nothing

-- Nested local binder id: unit/module absent (local scope always
-- carries an ordinal for 'readAstDoc').
localId :: String -> JVal
localId name = JObj [("entity", JStr "binding"),
  ("name", JStr name), ("ns", JStr "v"), ("ord", JNum "0")]

nestedWcBinder :: JVal
nestedWcBinder = JObj [("id", localId "$wc")]

nestedWcBind :: JVal
nestedWcBind = JObj [("binder", nestedWcBinder), ("rhs", JObj [])]

-- Lenient entry document: top-level 'main' whose right-hand side
-- closes over a nested '$wc' let binding.
nestedDoc :: JVal
nestedDoc = JObj [("module", JObj [("name", JStr "Main"), ("unit", JStr "main")]),
  ("bindings", JArr [JObj [("binder", JObj [("id", mainTop)]),
    ("rhs", JObj [("body", JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [nestedWcBind]), ("body", JObj [])])])]])]

nestedRecord :: JVal
nestedRecord = record [row mainTop 7, row wcTop 8]

nestedTuples :: [(Ident, MethodSpec, LaneVerdict)]
nestedTuples = [tuple mainTop 7 OutsideNativeIR, tuple wcTop 8 OutsideNativeIR]

-- Fully valid entry document for the genuine router path: same
-- nested '$wc' shape with every decoder-required key present.
litExpr :: JVal
litExpr = JObj [("e", JStr "lit"), ("lit", JObj [("l", JStr "number"),
  ("type", JStr "int"), ("value", JStr "0")])]

validClosure :: [JVal] -> JVal -> JVal
validClosure args body = JObj [("kind", JStr "closure"), ("update", JStr "single-entry"),
  ("ccs", JStr "caf"), ("free", JArr []), ("args", JArr args), ("body", body)]

validFormal :: String -> JVal
validFormal name =
  JObj [("id", localId name), ("reps", JArr [JStr "lifted"])]

validTopBinder :: JVal -> JVal
validTopBinder value = JObj [("id", value), ("reps", JArr [JStr "lifted"]),
  ("exported", JBool True)]

validNestedBinder :: String -> JVal
validNestedBinder name =
  JObj [("id", localId name), ("reps", JArr [JStr "lifted"])]

validNestedDoc :: JVal
validNestedDoc = JObj
  ([("format", JStr "jstg"), ("version", JStr "2.2-draft"),
    ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
    ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validTopBinder mainTop), ("rhs", validClosure [] (JObj [("e", JStr "let"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validNestedBinder "$wc"), ("rhs", validClosure [validFormal "n"] litExpr)]]), ("body", litExpr)]))]])]]),
    ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr []),
    ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
    ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])])

-- Genuine driver-shaped classification over one decoded record: the
-- row's own full identity selects the wanted worker (mirroring
-- 'SourceToJar.classifyRows'), so a floated worker is judged by the
-- real router instead of a hand-picked verdict.
wantedOfCheck :: Ident -> Either String WantedWorker
wantedOfCheck key =
  case (identUnit key, identModule key, identName key, identNs key) of
    (Just unit, Just modul, Just name, Just ns) ->
      Right (WantedWorker unit modul name ns)
    _ -> Left "record worker lacks a full qualified identity"

realClassify :: TargetRecord -> Ast.AstDoc -> JVal
  -> Either String [(Ident, MethodSpec, LaneVerdict)]
realClassify decoded ast docVal = mapM classify (targetRows decoded)
  where
    resolve aid = case lookupTargetBinding decoded aid of
      Left err -> Left (show err)
      Right binding -> Right binding
    classify (key, spec) = case wantedOfCheck key of
      Left why -> Left why
      Right want -> Right (key, spec,
        classifyWorkerDocWithTargets want spec
          (expDocSha expected) (expSrcSha expected) resolve ast docVal)

-- Full production slice on fixture values: decode, read the AST,
-- classify through the genuine router, decide through the typed
-- entry. A classification or AST refusal is a test-harness failure,
-- never a decision value.
realDecide :: JVal -> JVal -> Either String AutoDecision
realDecide docVal raw = do
  decoded <- either (Left . show) Right (decodeTargetRecord expected raw)
  ast <- Ast.readAstDoc docVal
  classified <- realClassify decoded ast docVal
  Right (decideAutoDoc expected ast decoded classified)

derivedChecks :: [(String,Bool)]
derivedChecks =
  [("derived nested worker scopes out instead of ghost-refusing",
      run expected nestedDoc nestedRecord nestedTuples == KeepOrdinary NoEligible)
  ,("derived worker plus genuine eligible still selects",
      run expected nestedDoc nestedRecord
        [tuple mainTop 7 (UniqueAdmitted (plan mainTop 7)), tuple wcTop 8 OutsideNativeIR]
        == RecompileOne (worker mainTop) (plan mainTop 7))
  ,("derived selectable worker still ghost-refuses",
      run expected nestedDoc nestedRecord
        [tuple mainTop 7 OutsideNativeIR, tuple wcTop 8 (UniqueAdmitted (plan wcTop 8))]
        == RefuseAuto (BadRecord (GhostRow (worker wcTop))))
  ,("derived ambiguous worker still ghost-refuses",
      run expected nestedDoc nestedRecord
        [tuple mainTop 7 OutsideNativeIR, tuple wcTop 8 AmbiguousLanes]
        == RefuseAuto (BadRecord (GhostRow (worker wcTop))))
  ,("fabricated name with no nested provenance still ghost-refuses",
      run expected nestedDoc (record [row mainTop 7, row second 8])
        [tuple mainTop 7 OutsideNativeIR, tuple second 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker second))))
  ,("derived worker classifies outside native IR through the real router",
      case realClassifyForValid of
        Right [(_, _, OutsideNativeIR), (_, _, OutsideNativeIR)] -> True
        _ -> False)
  ,("derived worker decides ordinary through the real pipeline",
      realDecide validNestedDoc nestedRecord == Right (KeepOrdinary NoEligible))
  ,("untyped and typed entries agree on the derived document",
      case realClassifyForValid of
        Right classified -> run expected validNestedDoc nestedRecord classified
          == decideAutoDocForValid classified
        Left _ -> False)
  ]
  where
    realClassifyForValid = do
      decoded <- either (Left . show) Right (decodeTargetRecord expected nestedRecord)
      ast <- Ast.readAstDoc validNestedDoc
      realClassify decoded ast validNestedDoc
    decideAutoDocForValid classified =
      case (decodeTargetRecord expected nestedRecord, Ast.readAstDoc validNestedDoc) of
        (Right decoded, Right ast) -> decideAutoDoc expected ast decoded classified
        _ -> RefuseAuto (BadRecord UnparseableRecord)

-- HOF-specialization fixtures ($hofspec GhostRow wave): the JSTG optimizer
-- pass 'known-hof-specialize' synthesizes fresh top-level bindings named
-- 'base$hofspecN' AFTER the entry document is emitted, so the record
-- carries a 'go1$hofspec0' row while the entry document binds only
-- 'go1' at top level. The pre-fix row check demands exact top-level
-- membership and refuses the whole build with
-- 'BadRecord (GhostRow (WorkerIdent ... "go1$hofspec0" ...))'. The
-- lenient tier below mirrors the existing header-only style; the valid
-- tier further below decodes a fully valid document and classifies
-- through the genuine router, exactly like the driver.
hofBase, hofClone, hofClone12, mapBase, mapClone3, cloneOfClone :: JVal
hofBase = identity "go1" Nothing
hofClone = identity "go1$hofspec0" Nothing
hofClone12 = identity "go1$hofspec12" Nothing
mapBase = identity "map" Nothing
mapClone3 = identity "map$hofspec3" Nothing
cloneOfClone = identity "go1$hofspec0$hofspec1" Nothing

evilClone, digitlessClone, emptyBaseClone, paddedClone, junkSuffixClone :: JVal
evilClone = identity "evil$hofspec0" Nothing
digitlessClone = identity "go1$hofspec" Nothing
emptyBaseClone = identity "$hofspec0" Nothing
paddedClone = identity "go1$hofspec01" Nothing
junkSuffixClone = identity "go1$hofspec0x" Nothing

foreignClone :: JVal
foreignClone = JObj [("entity",JStr "binding"),("unit",JStr "other"),
  ("module",JStr "Other"),("name",JStr "go1$hofspec0"),("ns",JStr "v")]

hofDoc :: JVal
hofDoc = document [hofBase]

hofRecord :: JVal
hofRecord = record [row hofBase 7, row hofClone 8]

hofTuples :: [(Ident, MethodSpec, LaneVerdict)]
hofTuples = [tuple hofBase 7 OutsideNativeIR, tuple hofClone 8 OutsideNativeIR]

-- Fully valid entry document for the genuine router path: a top-level
-- 'go1' closure with every decoder-required key present.
validHofDoc :: JVal
validHofDoc = JObj
  ([("format", JStr "jstg"), ("version", JStr "2.2-draft"),
    ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
    ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validTopBinder hofBase), ("rhs", validClosure [] litExpr)]])]]),
    ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr []),
    ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
    ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])])

hofspecChecks :: [(String,Bool)]
hofspecChecks =
  [("derived hofspec clone scopes out instead of ghost-refusing",
      run expected hofDoc hofRecord hofTuples == KeepOrdinary NoEligible)
  ,("derived clone plus genuine eligible still selects",
      run expected hofDoc hofRecord
        [tuple hofBase 7 (UniqueAdmitted (plan hofBase 7)), tuple hofClone 8 OutsideNativeIR]
        == RecompileOne (worker hofBase) (plan hofBase 7))
  ,("derived selectable clone still ghost-refuses",
      run expected hofDoc hofRecord
        [tuple hofBase 7 OutsideNativeIR, tuple hofClone 8 (UniqueAdmitted (plan hofClone 8))]
        == RefuseAuto (BadRecord (GhostRow (worker hofClone))))
  ,("derived ambiguous clone still ghost-refuses",
      run expected hofDoc hofRecord
        [tuple hofBase 7 OutsideNativeIR, tuple hofClone 8 AmbiguousLanes]
        == RefuseAuto (BadRecord (GhostRow (worker hofClone))))
  ,("multi-digit hofspec suffix scopes out",
      run expected hofDoc (record [row hofBase 7, row hofClone12 9])
        [tuple hofBase 7 OutsideNativeIR, tuple hofClone12 9 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("distinct base names scope out independently",
      run expected (document [hofBase, mapBase])
        (record [row hofBase 7, row hofClone 8, row mapBase 9, row mapClone3 10])
        [tuple hofBase 7 OutsideNativeIR, tuple hofClone 8 OutsideNativeIR,
         tuple mapBase 9 OutsideNativeIR, tuple mapClone3 10 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("clone of a clone scopes out through its document root",
      run expected hofDoc (record [row hofBase 7, row hofClone 8, row cloneOfClone 9])
        [tuple hofBase 7 OutsideNativeIR, tuple hofClone 8 OutsideNativeIR,
         tuple cloneOfClone 9 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("forged base with no document worker still ghost-refuses",
      run expected hofDoc (record [row hofBase 7, row evilClone 8])
        [tuple hofBase 7 OutsideNativeIR, tuple evilClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker evilClone))))
  ,("digitless hofspec tag still ghost-refuses",
      run expected hofDoc (record [row hofBase 7, row digitlessClone 8])
        [tuple hofBase 7 OutsideNativeIR, tuple digitlessClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker digitlessClone))))
  ,("empty hofspec base still ghost-refuses",
      run expected hofDoc (record [row hofBase 7, row emptyBaseClone 8])
        [tuple hofBase 7 OutsideNativeIR, tuple emptyBaseClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker emptyBaseClone))))
  ,("zero-padded hofspec suffix still ghost-refuses",
      run expected hofDoc (record [row hofBase 7, row paddedClone 8])
        [tuple hofBase 7 OutsideNativeIR, tuple paddedClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker paddedClone))))
  ,("junk hofspec suffix still ghost-refuses",
      run expected hofDoc (record [row hofBase 7, row junkSuffixClone 8])
        [tuple hofBase 7 OutsideNativeIR, tuple junkSuffixClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker junkSuffixClone))))
  ,("cross-unit hofspec forgery still ghost-refuses",
      run expected hofDoc (record [row hofBase 7, row foreignClone 8])
        [tuple hofBase 7 OutsideNativeIR, tuple foreignClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker foreignClone))))
  ,("derived clone classifies outside native IR through the real router",
      case realClassifyForHof of
        Right [(_, _, OutsideNativeIR), (_, _, OutsideNativeIR)] -> True
        _ -> False)
  ,("derived clone decides ordinary through the real pipeline",
      realDecide validHofDoc hofRecord == Right (KeepOrdinary NoEligible))
  ,("untyped and typed entries agree on the hofspec document",
      case realClassifyForHof of
        Right classified -> run expected validHofDoc hofRecord classified
          == decideAutoDocForHof classified
        Left _ -> False)
  ]
  where
    realClassifyForHof = do
      decoded <- either (Left . show) Right (decodeTargetRecord expected hofRecord)
      ast <- Ast.readAstDoc validHofDoc
      realClassify decoded ast validHofDoc
    decideAutoDocForHof classified =
      case (decodeTargetRecord expected hofRecord, Ast.readAstDoc validHofDoc) of
        (Right decoded, Right ast) -> decideAutoDoc expected ast decoded classified
        _ -> RefuseAuto (BadRecord UnparseableRecord)

-- Digit-suffixed, ordinal-carrying HOF base: the entry document binds
-- 'table1' as an internal top-level worker, so it carries 'ord' (exactly
-- as the frontend emits non-exported top-level binders), while the record
-- carries the compiler-synthesized 'table1$hofspec0' clone row without
-- 'ord' (exactly as the optimizer's fresh-clone minting emits it: base
-- name only, no ordinal). The trailing digit is part of the base name,
-- never an ordinal to strip: a document binding only 'table' does not
-- provision 'table1$hofspec0', which still refuses GhostRow fail-closed.
tableBase, tableBase2, tableClone, tableClone12, tableBare, tableEvil :: JVal
tableBase = identity "table1" (Just "0")
tableBase2 = identity "table2" (Just "0")
tableClone = identity "table1$hofspec0" Nothing
tableClone12 = identity "table1$hofspec12" Nothing
tableBare = identity "table" Nothing
tableEvil = identity "evil$hofspec0" Nothing

tableDoc :: JVal
tableDoc = document [tableBase, tableBase2, mainTop]

tableRecord :: JVal
tableRecord = record [row tableBase 7, row tableBase2 9, row tableClone 8]

tableTuples :: [(Ident, MethodSpec, LaneVerdict)]
tableTuples = [tuple tableBase 7 OutsideNativeIR, tuple tableBase2 9 OutsideNativeIR,
  tuple tableClone 8 OutsideNativeIR]

-- Fully valid entry document for the genuine router path: ordinal-carrying
-- 'table1'/'table2' closures plus the unnumbered 'main', every
-- decoder-required key present.
validTableItem :: JVal -> JVal
validTableItem value = JObj [("kind", JStr "bind"), ("rec", JBool False),
  ("binds", JArr [JObj [("binder", validTopBinder value),
    ("rhs", validClosure [] litExpr)]])]

validTableDoc :: JVal
validTableDoc = JObj
  ([("format", JStr "jstg"), ("version", JStr "2.2-draft"),
    ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
    ("bindings", JArr [validTableItem tableBase, validTableItem tableBase2,
      validTableItem mainTop]),
    ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr []),
    ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
    ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])])

tableOrdinalChecks :: [(String,Bool)]
tableOrdinalChecks =
  [("ordinal digit-suffixed base scopes out instead of ghost-refusing",
      run expected tableDoc tableRecord tableTuples == KeepOrdinary NoEligible)
  ,("ordinal clone plus genuine eligible still selects",
      run expected tableDoc tableRecord
        [tuple tableBase 7 (UniqueAdmitted (plan tableBase 7)),
         tuple tableBase2 9 OutsideNativeIR, tuple tableClone 8 OutsideNativeIR]
        == RecompileOne (worker tableBase) (plan tableBase 7))
  ,("ordinal selectable clone still ghost-refuses",
      run expected tableDoc tableRecord
        [tuple tableBase 7 OutsideNativeIR, tuple tableBase2 9 OutsideNativeIR,
         tuple tableClone 8 (UniqueAdmitted (plan tableClone 8))]
        == RefuseAuto (BadRecord (GhostRow (worker tableClone))))
  ,("ordinal ambiguous clone still ghost-refuses",
      run expected tableDoc tableRecord
        [tuple tableBase 7 OutsideNativeIR, tuple tableBase2 9 OutsideNativeIR,
         tuple tableClone 8 AmbiguousLanes]
        == RefuseAuto (BadRecord (GhostRow (worker tableClone))))
  ,("bare table without the digit is not the base",
      run expected (document [tableBare, tableBase2, mainTop])
        (record [row tableClone 8])
        [tuple tableClone 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker tableClone))))
  ,("two ordinal digit-suffixed clones scope out",
      run expected tableDoc
        (record [row tableBase 7, row tableBase2 9, row tableClone 8,
          row (identity "table2$hofspec1" Nothing) 10])
        (tableTuples ++ [tuple (identity "table2$hofspec1" Nothing) 10 OutsideNativeIR])
        == KeepOrdinary NoEligible)
  ,("multi-digit ordinal hofspec suffix scopes out",
      run expected tableDoc (record [row tableBase 7, row tableClone12 9])
        [tuple tableBase 7 OutsideNativeIR, tuple tableClone12 9 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("forged ordinal-document base still ghost-refuses",
      run expected tableDoc (record [row tableBase 7, row tableEvil 8])
        [tuple tableBase 7 OutsideNativeIR, tuple tableEvil 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker tableEvil))))
  ,("ordinal clone decides ordinary through the real pipeline",
      realDecide validTableDoc tableRecord == Right (KeepOrdinary NoEligible))
  ,("untyped and typed entries agree on the ordinal document",
      case realClassifyForTable of
        Right classified -> run expected validTableDoc tableRecord classified
          == decideAutoDocForTable classified
        Left _ -> False)
  ]
  where
    realClassifyForTable = do
      decoded <- either (Left . show) Right (decodeTargetRecord expected tableRecord)
      ast <- Ast.readAstDoc validTableDoc
      realClassify decoded ast validTableDoc
    decideAutoDocForTable classified =
      case (decodeTargetRecord expected tableRecord, Ast.readAstDoc validTableDoc) of
        (Right decoded, Right ast) -> decideAutoDoc expected ast decoded classified
        _ -> RefuseAuto (BadRecord UnparseableRecord)

-- Lambda-lifted fixtures ($lifted GhostRow wave): lambda-lifting
-- synthesizes fresh top-level bindings named 'base$liftedN' AFTER the
-- entry document is emitted (or floats a nested binder 'base' passed
-- into the nested pool), so the record carries a 'go$lifted1' row while
-- the entry document binds only 'go' at top level (or only nested under
-- 'main'). The pre-fix row check demands exact top-level membership and
-- refuses the whole build with
-- 'BadRecord (GhostRow (WorkerIdent ... "go$lifted1" ...))'. The lenient
-- tier below mirrors the existing header-only style; the valid tier
-- further below decodes fully valid documents and classifies through the
-- genuine router, exactly like the driver. See
-- Note [Derived $lifted worker provenance] in 'NativePlanAuto'.
goTop, dsTop :: JVal
goTop = identity "go" Nothing
dsTop = identity "ds" Nothing

goLifted, dsLifted, goLifted12 :: JVal
goLifted = identity "go$lifted1" Nothing
dsLifted = identity "ds$lifted1" Nothing
goLifted12 = identity "go$lifted12" Nothing

chainedGoLH, chainedGoHL :: JVal
chainedGoLH = identity "go$lifted0$hofspec1" Nothing
chainedGoHL = identity "go$hofspec0$lifted1" Nothing

evilLifted, digitlessLifted, emptyLiftedBase, paddedLifted, junkLifted :: JVal
evilLifted = identity "evil$lifted0" Nothing
digitlessLifted = identity "go$lifted" Nothing
emptyLiftedBase = identity "$lifted0" Nothing
paddedLifted = identity "go$lifted01" Nothing
junkLifted = identity "go$lifted0x" Nothing

foreignLifted :: JVal
foreignLifted = JObj [("entity",JStr "binding"),("unit",JStr "other"),
  ("module",JStr "Other"),("name",JStr "go$lifted1"),("ns",JStr "v")]

liftedTopDoc :: JVal
liftedTopDoc = document [goTop, dsTop]

liftedTopRecord :: JVal
liftedTopRecord = record [row goTop 7, row goLifted 8]

liftedTopTuples :: [(Ident, MethodSpec, LaneVerdict)]
liftedTopTuples = [tuple goTop 7 OutsideNativeIR, tuple goLifted 8 OutsideNativeIR]

-- Lenient entry document with 'go' nested under 'main' (the live
-- loop-worker shape: the loop worker the record later carries as
-- 'go$lifted1'\/'ds$lifted1' is bound only in a nested position).
nestedGoBind :: JVal
nestedGoBind = JObj [("binder", JObj [("id", localId "go")]), ("rhs", JObj [])]

nestedDsBind :: JVal
nestedDsBind = JObj [("binder", JObj [("id", localId "ds")]), ("rhs", JObj [])]

nestedGoDoc, nestedDsDoc :: JVal
nestedGoDoc = JObj [("module", JObj [("name", JStr "Main"), ("unit", JStr "main")]),
  ("bindings", JArr [JObj [("binder", JObj [("id", mainTop)]),
    ("rhs", JObj [("body", JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [nestedGoBind]), ("body", JObj [])])])]])]
nestedDsDoc = JObj [("module", JObj [("name", JStr "Main"), ("unit", JStr "main")]),
  ("bindings", JArr [JObj [("binder", JObj [("id", mainTop)]),
    ("rhs", JObj [("body", JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [nestedDsBind]), ("body", JObj [])])])]])]

nestedGoRecord :: JVal
nestedGoRecord = record [row mainTop 7, row goLifted 8]

nestedGoTuples :: [(Ident, MethodSpec, LaneVerdict)]
nestedGoTuples = [tuple mainTop 7 OutsideNativeIR, tuple goLifted 8 OutsideNativeIR]

-- Fully valid entry documents for the genuine router path: a top-level
-- 'go' closure, and a top-level 'main' closure with nested 'go'.
validLiftedTopDoc :: JVal
validLiftedTopDoc = JObj
  ([("format", JStr "jstg"), ("version", JStr "2.2-draft"),
    ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
    ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validTopBinder goTop), ("rhs", validClosure [] litExpr)]])]]),
    ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr []),
    ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
    ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])])

validNestedGoDoc :: JVal
validNestedGoDoc = JObj
  ([("format", JStr "jstg"), ("version", JStr "2.2-draft"),
    ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
    ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validTopBinder mainTop), ("rhs", validClosure [] (JObj [("e", JStr "let"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validNestedBinder "go"), ("rhs", validClosure [validFormal "n"] litExpr)]]), ("body", litExpr)]))]])]]),
    ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr []),
    ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
    ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])])

-- Optimizer-minted inert worker fixtures (pixel w174 GhostRow wave): see
-- Note [Compiler-derived inert worker rows] in 'NativePlanAuto'. The
-- document binds only 'go' and 'ds' at top level.
optimizerRow :: String -> JVal
optimizerRow name = identity name Nothing

optimizerInert :: String -> Bool
optimizerInert name =
  run expected liftedTopDoc (record [row goTop 7, row ghost 8])
    [tuple goTop 7 OutsideNativeIR, tuple ghost 8 OutsideNativeIR]
    == KeepOrdinary NoEligible
  where ghost = optimizerRow name

optimizerRefused :: String -> Bool
optimizerRefused name =
  run expected liftedTopDoc (record [row goTop 7, row ghost 8])
    [tuple goTop 7 OutsideNativeIR, tuple ghost 8 OutsideNativeIR]
    == RefuseAuto (BadRecord (GhostRow (worker ghost)))
  where ghost = optimizerRow name

optimizerChecks :: [(String,Bool)]
optimizerChecks =
  [("hot licm hoist scopes out", optimizerInert "go_hot_licm0")
  ,("multi-digit hot licm scopes out", optimizerInert "go_hot_licm102")
  ,("worker hot licm scopes out on a derived base", optimizerInert "$wgo_hot_licm57")
  ,("constructor specialization let scopes out", optimizerInert "go$cslet")
  ,("constructor specialization chained on worker scopes out", optimizerInert "$wgo$cslet")
  ,("static argument clone scopes out", optimizerInert "go_sat")
  ,("static argument clone lifted scopes out", optimizerInert "go_sat$lifted1")
  ,("hofspec nested-free base keeps top-level anchor", optimizerInert "go$hofspec0")
  ,("char builder sink family scopes out", optimizerInert "cbs_sink_83")
  ,("char builder rev family scopes out", optimizerInert "cbs_rev_0")
  ,("stream fold join loop scopes out", optimizerInert "sff_jloop")
  ,("stream fold join loop numbered scopes out", optimizerInert "sff_jloop_3")
  ,("bare specialization prefix scopes out", optimizerInert "$sgo")
  ,("worker over bare specialization scopes out", optimizerInert "$w$sgo")
  ,("hofspec over bare specialization scopes out", optimizerInert "$w$sgo$hofspec0")
  ,("forged specialization base still ghost-refuses", optimizerRefused "$sevil")
  ,("bare specialization prefix still ghost-refuses", optimizerRefused "$s")
  ,("infix specialization spelling still ghost-refuses", optimizerRefused "evil$sgo")
  ,("selectable bare specialization still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row (optimizerRow "$sgo") 8])
        [tuple goTop 7 OutsideNativeIR
        ,tuple (optimizerRow "$sgo") 8 (UniqueAdmitted (plan (optimizerRow "$sgo") 8))]
        == RefuseAuto (BadRecord (GhostRow (worker (optimizerRow "$sgo")))))
  ,("forged hot licm base still ghost-refuses", optimizerRefused "evil_hot_licm0")
  ,("padded hot licm suffix still ghost-refuses", optimizerRefused "go_hot_licm01")
  ,("digitless hot licm still ghost-refuses", optimizerRefused "go_hot_licm")
  ,("forged cs base still ghost-refuses", optimizerRefused "evil$cslet")
  ,("empty cs reason still ghost-refuses", optimizerRefused "go$cs")
  ,("non-letter cs reason still ghost-refuses", optimizerRefused "go$cs_x")
  ,("forged sat owner still ghost-refuses", optimizerRefused "evil_sat")
  ,("bare sat suffix still ghost-refuses", optimizerRefused "_sat")
  ,("unlisted synthetic family still ghost-refuses", optimizerRefused "cbs_evil_1")
  ,("synthetic family padded ordinal still ghost-refuses", optimizerRefused "cbs_sink_01")
  ,("synthetic family without ordinal still ghost-refuses", optimizerRefused "cbs_sink")
  ,("bare sff typo still ghost-refuses", optimizerRefused "sff_jloopx")
  ,("selectable hot licm clone still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row (optimizerRow "go_hot_licm0") 8])
        [tuple goTop 7 OutsideNativeIR
        ,tuple (optimizerRow "go_hot_licm0") 8 (UniqueAdmitted (plan (optimizerRow "go_hot_licm0") 8))]
        == RefuseAuto (BadRecord (GhostRow (worker (optimizerRow "go_hot_licm0")))))
  ,("selectable synthetic family still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row (optimizerRow "sff_jloop") 8])
        [tuple goTop 7 OutsideNativeIR
        ,tuple (optimizerRow "sff_jloop") 8 (UniqueAdmitted (plan (optimizerRow "sff_jloop") 8))]
        == RefuseAuto (BadRecord (GhostRow (worker (optimizerRow "sff_jloop")))))
  ]

liftedChecks :: [(String,Bool)]
liftedChecks =
  [("lifted top-level base scopes out instead of ghost-refusing",
      run expected liftedTopDoc liftedTopRecord liftedTopTuples == KeepOrdinary NoEligible)
  ,("lifted nested base scopes out instead of ghost-refusing",
      run expected nestedGoDoc nestedGoRecord nestedGoTuples == KeepOrdinary NoEligible)
  ,("second nested base scopes out",
      run expected nestedDsDoc (record [row mainTop 7, row dsLifted 8])
        [tuple mainTop 7 OutsideNativeIR, tuple dsLifted 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("lifted clone plus genuine eligible still selects",
      run expected liftedTopDoc liftedTopRecord
        [tuple goTop 7 (UniqueAdmitted (plan goTop 7)), tuple goLifted 8 OutsideNativeIR]
        == RecompileOne (worker goTop) (plan goTop 7))
  ,("lifted selectable clone still ghost-refuses",
      run expected liftedTopDoc liftedTopRecord
        [tuple goTop 7 OutsideNativeIR, tuple goLifted 8 (UniqueAdmitted (plan goLifted 8))]
        == RefuseAuto (BadRecord (GhostRow (worker goLifted))))
  ,("lifted ambiguous clone still ghost-refuses",
      run expected liftedTopDoc liftedTopRecord
        [tuple goTop 7 OutsideNativeIR, tuple goLifted 8 AmbiguousLanes]
        == RefuseAuto (BadRecord (GhostRow (worker goLifted))))
  ,("multi-digit lifted suffix scopes out",
      run expected liftedTopDoc (record [row goTop 7, row goLifted12 9])
        [tuple goTop 7 OutsideNativeIR, tuple goLifted12 9 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("chained lifted-hofspec suffix scopes out",
      run expected liftedTopDoc
        (record [row goTop 7, row chainedGoHL 8, row chainedGoLH 9])
        [tuple goTop 7 OutsideNativeIR, tuple chainedGoHL 8 OutsideNativeIR,
         tuple chainedGoLH 9 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("chained nested-base lifted-hofspec scopes out",
      run expected nestedGoDoc (record [row mainTop 7, row chainedGoLH 8])
        [tuple mainTop 7 OutsideNativeIR, tuple chainedGoLH 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("forged lifted base still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row evilLifted 8])
        [tuple goTop 7 OutsideNativeIR, tuple evilLifted 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker evilLifted))))
  ,("lifted nested-spelling mismatch still ghost-refuses",
      run expected nestedDoc (record [row mainTop 7, row goLifted 8])
        [tuple mainTop 7 OutsideNativeIR, tuple goLifted 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker goLifted))))
  ,("digitless lifted tag still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row digitlessLifted 8])
        [tuple goTop 7 OutsideNativeIR, tuple digitlessLifted 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker digitlessLifted))))
  ,("empty lifted base still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row emptyLiftedBase 8])
        [tuple goTop 7 OutsideNativeIR, tuple emptyLiftedBase 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker emptyLiftedBase))))
  ,("zero-padded lifted suffix still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row paddedLifted 8])
        [tuple goTop 7 OutsideNativeIR, tuple paddedLifted 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker paddedLifted))))
  ,("junk lifted suffix still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row junkLifted 8])
        [tuple goTop 7 OutsideNativeIR, tuple junkLifted 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker junkLifted))))
  ,("cross-unit lifted forgery still ghost-refuses",
      run expected liftedTopDoc (record [row goTop 7, row foreignLifted 8])
        [tuple goTop 7 OutsideNativeIR, tuple foreignLifted 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker foreignLifted))))
  ,("lifted clone classifies outside native IR through the real router",
      case realClassifyForLiftedTop of
        Right [(_, _, OutsideNativeIR), (_, _, OutsideNativeIR)] -> True
        _ -> False)
  ,("lifted clone decides ordinary through the real pipeline",
      realDecide validLiftedTopDoc liftedTopRecord == Right (KeepOrdinary NoEligible))
  ,("lifted nested clone decides ordinary through the real pipeline",
      realDecide validNestedGoDoc nestedGoRecord == Right (KeepOrdinary NoEligible))
  ,("untyped and typed entries agree on the lifted document",
      case realClassifyForLiftedTop of
        Right classified -> run expected validLiftedTopDoc liftedTopRecord classified
          == decideAutoDocForLiftedTop classified
        Left _ -> False)
  ,("untyped and typed entries agree on the nested lifted document",
      case realClassifyForNestedGo of
        Right classified -> run expected validNestedGoDoc nestedGoRecord classified
          == decideAutoDocForNestedGo classified
        Left _ -> False)
  ]
  where
    realClassifyForLiftedTop = do
      decoded <- either (Left . show) Right (decodeTargetRecord expected liftedTopRecord)
      ast <- Ast.readAstDoc validLiftedTopDoc
      realClassify decoded ast validLiftedTopDoc
    decideAutoDocForLiftedTop classified =
      case (decodeTargetRecord expected liftedTopRecord, Ast.readAstDoc validLiftedTopDoc) of
        (Right decoded, Right ast) -> decideAutoDoc expected ast decoded classified
        _ -> RefuseAuto (BadRecord UnparseableRecord)
    realClassifyForNestedGo = do
      decoded <- either (Left . show) Right (decodeTargetRecord expected nestedGoRecord)
      ast <- Ast.readAstDoc validNestedGoDoc
      realClassify decoded ast validNestedGoDoc
    decideAutoDocForNestedGo classified =
      case (decodeTargetRecord expected nestedGoRecord, Ast.readAstDoc validNestedGoDoc) of
        (Right decoded, Right ast) -> decideAutoDoc expected ast decoded classified
        _ -> RefuseAuto (BadRecord UnparseableRecord)

-- GHC worker-wave fixtures (derived-worker GhostRow wave): the GHC
-- worker/wrapper split, SpecConstr cloning, and class instance-method
-- elaboration synthesize fresh top-level bindings AFTER the entry
-- document is emitted, so the record carries a '$wloop' row (the
-- '$wgo' worker shape), a 'callA_$sspecLoop' row (the SpecConstr shape),
-- or a '$fEqBox_$cmyEq' row (the instance-method '<dfun>_$c<method>'
-- shape) while the entry document binds only the anchor
-- ('loop', 'callA', '$fEqBox') at top level. The pre-fix row check
-- demands exact top-level membership (plus nested spellings and
-- '$hofspec'/'$lifted'-only provenance) and refuses the whole build with
-- 'BadRecord (GhostRow (WorkerIdent ... "$wloop" ...))'. The lenient
-- tier below mirrors the existing header-only style; the valid tier
-- further below decodes a fully valid document and classifies through
-- the genuine router, exactly like the driver. See
-- Note [Derived GHC worker provenance] in 'NativePlanAuto'.
loopBase, loopWorker, specCaller, specClone, dfunBase, dfunMeth :: JVal
loopBase = identity "loop" Nothing
loopWorker = identity "$wloop" Nothing
specCaller = identity "callA" Nothing
specClone = identity "callA_$sspecLoop" Nothing
dfunBase = identity "$fEqBox" Nothing
dfunMeth = identity "$fEqBox_$cmyEq" Nothing

evilWorker, bareWorker, infixWorker, emptySpecAnchor, emptySpecRest :: JVal
evilWorker = identity "$wevil" Nothing
bareWorker = identity "$w" Nothing
infixWorker = identity "a$wb" Nothing
emptySpecAnchor = identity "_$sfoo" Nothing
emptySpecRest = identity "callA_$s" Nothing

chainedWorkerHof, chainedLiftedSpec :: JVal
chainedWorkerHof = identity "$wloop$hofspec0" Nothing
chainedLiftedSpec = identity "loop$lifted0_$sfoo" Nothing

foreignWorker :: JVal
foreignWorker = JObj [("entity",JStr "binding"),("unit",JStr "other"),
  ("module",JStr "Other"),("name",JStr "$wloop"),("ns",JStr "v")]

joinRow :: JVal
joinRow = identity "$j" Nothing

workerDoc, specDoc, dfunDoc :: JVal
workerDoc = document [loopBase]
specDoc = document [specCaller]
dfunDoc = document [dfunBase]

workerRecord :: JVal
workerRecord = record [row loopBase 7, row loopWorker 8]

workerTuples :: [(Ident, MethodSpec, LaneVerdict)]
workerTuples = [tuple loopBase 7 OutsideNativeIR, tuple loopWorker 8 OutsideNativeIR]

specRecord :: JVal
specRecord = record [row specCaller 7, row specClone 8]

specTuples :: [(Ident, MethodSpec, LaneVerdict)]
specTuples = [tuple specCaller 7 OutsideNativeIR, tuple specClone 8 OutsideNativeIR]

dfunRecord :: JVal
dfunRecord = record [row dfunBase 7, row dfunMeth 8]

dfunTuples :: [(Ident, MethodSpec, LaneVerdict)]
dfunTuples = [tuple dfunBase 7 OutsideNativeIR, tuple dfunMeth 8 OutsideNativeIR]

-- Lenient entry document with a join point '$j' nested under 'main'
-- (GHC binds join points as nested 'let-no-escape' binders, so the
-- exact spelling sits in the nested pool while the record carries a
-- top-level '$j' row).
nestedJDoc :: JVal
nestedJDoc = JObj [("module", JObj [("name", JStr "Main"), ("unit", JStr "main")]),
  ("bindings", JArr [JObj [("binder", JObj [("id", mainTop)]),
    ("rhs", JObj [("body", JObj [("e", JStr "let-no-escape"), ("rec", JBool False),
      ("binds", JArr [JObj [("binder", JObj [("id", localId "$j")]), ("rhs", JObj [])]]),
      ("body", JObj [])])])]])]

nestedJRecord :: JVal
nestedJRecord = record [row mainTop 7, row joinRow 8]

nestedJTuples :: [(Ident, MethodSpec, LaneVerdict)]
nestedJTuples = [tuple mainTop 7 OutsideNativeIR, tuple joinRow 8 OutsideNativeIR]

-- Fully valid entry document for the genuine router path: a top-level
-- 'loop' closure with every decoder-required key present.
validWorkerDoc :: JVal
validWorkerDoc = JObj
  ([("format", JStr "jstg"), ("version", JStr "2.2-draft"),
    ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
    ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [JObj [("binder", validTopBinder loopBase), ("rhs", validClosure [] litExpr)]])]]),
    ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr []),
    ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
    ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])])

workerSpecChecks :: [(String,Bool)]
workerSpecChecks =
  [("worker wrapper scopes out instead of ghost-refusing",
      run expected workerDoc workerRecord workerTuples == KeepOrdinary NoEligible)
  ,("worker plus genuine eligible still selects",
      run expected workerDoc workerRecord
        [tuple loopBase 7 (UniqueAdmitted (plan loopBase 7)), tuple loopWorker 8 OutsideNativeIR]
        == RecompileOne (worker loopBase) (plan loopBase 7))
  ,("worker selectable clone still ghost-refuses",
      run expected workerDoc workerRecord
        [tuple loopBase 7 OutsideNativeIR, tuple loopWorker 8 (UniqueAdmitted (plan loopWorker 8))]
        == RefuseAuto (BadRecord (GhostRow (worker loopWorker))))
  ,("worker ambiguous clone still ghost-refuses",
      run expected workerDoc workerRecord
        [tuple loopBase 7 OutsideNativeIR, tuple loopWorker 8 AmbiguousLanes]
        == RefuseAuto (BadRecord (GhostRow (worker loopWorker))))
  ,("specconstr clone scopes out on its caller anchor",
      run expected specDoc specRecord specTuples == KeepOrdinary NoEligible)
  ,("specconstr selectable clone still ghost-refuses",
      run expected specDoc specRecord
        [tuple specCaller 7 OutsideNativeIR, tuple specClone 8 (UniqueAdmitted (plan specClone 8))]
        == RefuseAuto (BadRecord (GhostRow (worker specClone))))
  ,("instance-method clone scopes out on its dfun anchor",
      run expected dfunDoc dfunRecord dfunTuples == KeepOrdinary NoEligible)
  ,("instance-method selectable clone still ghost-refuses",
      run expected dfunDoc dfunRecord
        [tuple dfunBase 7 OutsideNativeIR, tuple dfunMeth 8 (UniqueAdmitted (plan dfunMeth 8))]
        == RefuseAuto (BadRecord (GhostRow (worker dfunMeth))))
  ,("chained worker-hofspec scopes out",
      run expected workerDoc (record [row loopBase 7, row chainedWorkerHof 8])
        [tuple loopBase 7 OutsideNativeIR, tuple chainedWorkerHof 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("chained lifted-spec scopes out",
      run expected workerDoc (record [row loopBase 7, row chainedLiftedSpec 8])
        [tuple loopBase 7 OutsideNativeIR, tuple chainedLiftedSpec 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("forged worker anchor still ghost-refuses",
      run expected workerDoc (record [row loopBase 7, row evilWorker 8])
        [tuple loopBase 7 OutsideNativeIR, tuple evilWorker 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker evilWorker))))
  ,("bare worker prefix still ghost-refuses",
      run expected workerDoc (record [row loopBase 7, row bareWorker 8])
        [tuple loopBase 7 OutsideNativeIR, tuple bareWorker 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker bareWorker))))
  ,("infix dollar-w confers no provenance",
      run expected workerDoc (record [row loopBase 7, row infixWorker 8])
        [tuple loopBase 7 OutsideNativeIR, tuple infixWorker 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker infixWorker))))
  ,("empty spec anchor still ghost-refuses",
      run expected specDoc (record [row specCaller 7, row emptySpecAnchor 8])
        [tuple specCaller 7 OutsideNativeIR, tuple emptySpecAnchor 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker emptySpecAnchor))))
  ,("empty spec rest still ghost-refuses",
      run expected specDoc (record [row specCaller 7, row emptySpecRest 8])
        [tuple specCaller 7 OutsideNativeIR, tuple emptySpecRest 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker emptySpecRest))))
  ,("cross-unit worker forgery still ghost-refuses",
      run expected workerDoc (record [row loopBase 7, row foreignWorker 8])
        [tuple loopBase 7 OutsideNativeIR, tuple foreignWorker 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker foreignWorker))))
  ,("nested join spelling scopes out instead of ghost-refusing",
      run expected nestedJDoc nestedJRecord nestedJTuples == KeepOrdinary NoEligible)
  ,("join selectable lane still ghost-refuses",
      run expected nestedJDoc nestedJRecord
        [tuple mainTop 7 OutsideNativeIR, tuple joinRow 8 (UniqueAdmitted (plan joinRow 8))]
        == RefuseAuto (BadRecord (GhostRow (worker joinRow))))
  ,("worker clone classifies outside native IR through the real router",
      case realClassifyForWorker of
        Right [(_, _, OutsideNativeIR), (_, _, OutsideNativeIR)] -> True
        _ -> False)
  ,("worker clone decides ordinary through the real pipeline",
      realDecide validWorkerDoc workerRecord == Right (KeepOrdinary NoEligible))
  ,("untyped and typed entries agree on the worker document",
      case realClassifyForWorker of
        Right classified -> run expected validWorkerDoc workerRecord classified
          == decideAutoDocForWorker classified
        Left _ -> False)
  ]
  where
    realClassifyForWorker = do
      decoded <- either (Left . show) Right (decodeTargetRecord expected workerRecord)
      ast <- Ast.readAstDoc validWorkerDoc
      realClassify decoded ast validWorkerDoc
    decideAutoDocForWorker classified =
      case (decodeTargetRecord expected workerRecord, Ast.readAstDoc validWorkerDoc) of
        (Right decoded, Right ast) -> decideAutoDoc expected ast decoded classified
        _ -> RefuseAuto (BadRecord UnparseableRecord)

-- W182 GhostRow wave (d4 NewSmallArray + 8aec ds$l/$cshowsPrec/apply
-- clusters): late JSTG suffixes sit OUTSIDE GHC's '$w'/'$s' prefixes (live
-- d4 '$wgo$cslet' with only '$wgo' bound), GHC liberate-case mints
-- '$l<base>' outside workers ('$l$wfoo', '$lfoo'), and GHC SAT mints
-- two-level '<loop>_<owner>_sat' workers ('foo_ds_sat',
-- '$fShowT_$cshowsPrec_sat'). Each shape admits only while its lane is
-- inert and every anchor is document-bound; forged bases, digit-suffixed
-- '_sat', cross-unit rows, and active-lane non-document workers still
-- refuse GhostRow fail-closed. See Note [Compiler-derived inert worker
-- rows] and Note [Derived GHC worker provenance] in 'NativePlanAuto'.
wgoTop, wgoCslet, wgoSat, wgoLicm :: JVal
wgoTop = identity "$wgo" Nothing
wgoCslet = identity "$wgo$cslet" Nothing
wgoSat = identity "$wgo_sat" Nothing
wgoLicm = identity "$wgo_hot_licm57" Nothing

-- The d4 shape: the entry document binds ONLY the GHC worker '$wgo'
-- (the wrapper 'go' never reaches the document); the record carries the
-- ConstructorSpecialize clone '$wgo$cslet'.
wgoOnlyDoc :: JVal
wgoOnlyDoc = document [wgoTop]

wgoOnlyTuples :: JVal -> [(Ident, MethodSpec, LaneVerdict)]
wgoOnlyTuples ghost =
  [tuple wgoTop 7 OutsideNativeIR, tuple ghost 8 OutsideNativeIR]

-- Nested-only '$wgo' (the float-pool shape): top-level 'main' with a
-- nested '$wgo' let binder.
nestedWgoBind :: JVal
nestedWgoBind = JObj [("binder", JObj [("id", localId "$wgo")]), ("rhs", JObj [])]

nestedWgoDoc :: JVal
nestedWgoDoc = JObj [("module", JObj [("name", JStr "Main"), ("unit", JStr "main")]),
  ("bindings", JArr [JObj [("binder", JObj [("id", mainTop)]),
    ("rhs", JObj [("body", JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [nestedWgoBind]), ("body", JObj [])])])]])]

-- Liberate-case rows: '$l<base>' over a top-level or nested anchor.
liberGo, liberWgo, liberApply, liberMeth, liberEvil, bareLiber :: JVal
liberGo = identity "$lgo" Nothing
liberWgo = identity "$l$wgo" Nothing
liberApply = identity "$lapply" Nothing
liberMeth = identity "$l$fShowT_$cshowsPrec" Nothing
liberEvil = identity "$levil" Nothing
bareLiber = identity "$l" Nothing

foreignLiber :: JVal
foreignLiber = JObj [("entity",JStr "binding"),("unit",JStr "other"),
  ("module",JStr "Other"),("name",JStr "$lgo"),("ns",JStr "v")]

methTop, methSat :: JVal
methTop = identity "$fShowT_$cshowsPrec" Nothing
methSat = identity "$fShowT_$cshowsPrec_sat" Nothing

-- Two-level GHC SAT workers: '<loop>_<owner>_sat' with a top-level
-- owner and a nested loop.
fooDsSat, evilDsSat, fooEvilSat, fooDsSat0, applyGoSat, forgedWgoCslet :: JVal
fooDsSat = identity "foo_ds_sat" Nothing
evilDsSat = identity "evil_ds_sat" Nothing
fooEvilSat = identity "foo_evil_sat" Nothing
fooDsSat0 = identity "foo_ds_sat0" Nothing
applyGoSat = identity "apply_go_sat" Nothing
forgedWgoCslet = identity "$wevil$cslet" Nothing

foreignWgoCslet :: JVal
foreignWgoCslet = JObj [("entity",JStr "binding"),("unit",JStr "other"),
  ("module",JStr "Other"),("name",JStr "$wgo$cslet"),("ns",JStr "v")]

-- Top-level owner with a nested loop (the '<loop>_<owner>' pool shape).
nestedLoopDoc :: JVal -> String -> JVal
nestedLoopDoc top loop = JObj [("module", JObj [("name", JStr "Main"), ("unit", JStr "main")]),
  ("bindings", JArr [JObj [("binder", JObj [("id", top)]),
    ("rhs", JObj [("body", JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [JObj [("binder", JObj [("id", localId loop)]), ("rhs", JObj [])]]),
      ("body", JObj [])])])]])]

ghostRow182Checks :: [(String,Bool)]
ghostRow182Checks =
  [("d4 suffix-outside-worker scopes out on a lone top-level anchor",
      run expected wgoOnlyDoc (record [row wgoTop 7, row wgoCslet 8])
        (wgoOnlyTuples wgoCslet) == KeepOrdinary NoEligible)
  ,("d4 sat-outside-worker scopes out on a lone top-level anchor",
      run expected wgoOnlyDoc (record [row wgoTop 7, row wgoSat 8])
        (wgoOnlyTuples wgoSat) == KeepOrdinary NoEligible)
  ,("d4 licm-outside-worker scopes out on a lone top-level anchor",
      run expected wgoOnlyDoc (record [row wgoTop 7, row wgoLicm 8])
        (wgoOnlyTuples wgoLicm) == KeepOrdinary NoEligible)
  ,("d4 suffix-outside-worker scopes out on a nested-only anchor",
      run expected nestedWgoDoc (record [row mainTop 7, row wgoCslet 8])
        [tuple mainTop 7 OutsideNativeIR, tuple wgoCslet 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("liberate prefix scopes out on a top-level anchor",
      run expected (document [goTop]) (record [row goTop 7, row liberGo 8])
        [tuple goTop 7 OutsideNativeIR, tuple liberGo 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("liberate outside worker scopes out through the wrapper anchor",
      run expected (document [goTop]) (record [row goTop 7, row liberWgo 8])
        [tuple goTop 7 OutsideNativeIR, tuple liberWgo 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("liberate prefix scopes out on a nested anchor",
      run expected nestedGoDoc (record [row mainTop 7, row liberGo 8])
        [tuple mainTop 7 OutsideNativeIR, tuple liberGo 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("liberate method worker scopes out on its top-level method",
      run expected (document [methTop]) (record [row methTop 7, row liberMeth 8])
        [tuple methTop 7 OutsideNativeIR, tuple liberMeth 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("sat of instance method scopes out on its top-level method",
      run expected (document [methTop]) (record [row methTop 7, row methSat 8])
        [tuple methTop 7 OutsideNativeIR, tuple methSat 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("two-level sat scopes out on a top owner plus nested loop",
      run expected (nestedLoopDoc dsTop "foo")
        (record [row dsTop 7, row fooDsSat 8])
        [tuple dsTop 7 OutsideNativeIR, tuple fooDsSat 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("two-level sat scopes out for an apply loop under its owner",
      run expected (nestedLoopDoc goTop "apply")
        (record [row goTop 7, row applyGoSat 8])
        [tuple goTop 7 OutsideNativeIR, tuple applyGoSat 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("liberate apply scopes out on a nested anchor",
      run expected (nestedLoopDoc mainTop "apply")
        (record [row mainTop 7, row liberApply 8])
        [tuple mainTop 7 OutsideNativeIR, tuple liberApply 8 OutsideNativeIR]
        == KeepOrdinary NoEligible)
  ,("forged lone-worker suffix still ghost-refuses",
      run expected (document [mapBase]) (record [row forgedWgoCslet 8])
        [tuple forgedWgoCslet 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker forgedWgoCslet))))
  ,("cross-unit suffix-outside-worker still ghost-refuses",
      run expected wgoOnlyDoc (record [row wgoTop 7, row foreignWgoCslet 8])
        [tuple wgoTop 7 OutsideNativeIR, tuple foreignWgoCslet 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker foreignWgoCslet))))
  ,("bare liberate prefix still ghost-refuses",
      run expected (document [goTop]) (record [row goTop 7, row bareLiber 8])
        [tuple goTop 7 OutsideNativeIR, tuple bareLiber 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker bareLiber))))
  ,("forged liberate base still ghost-refuses",
      run expected (document [goTop]) (record [row goTop 7, row liberEvil 8])
        [tuple goTop 7 OutsideNativeIR, tuple liberEvil 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker liberEvil))))
  ,("cross-unit liberate forgery still ghost-refuses",
      run expected (document [goTop]) (record [row goTop 7, row foreignLiber 8])
        [tuple goTop 7 OutsideNativeIR, tuple foreignLiber 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker foreignLiber))))
  ,("selectable liberate worker still ghost-refuses",
      run expected (document [goTop]) (record [row goTop 7, row liberGo 8])
        [tuple goTop 7 OutsideNativeIR
        ,tuple liberGo 8 (UniqueAdmitted (plan liberGo 8))]
        == RefuseAuto (BadRecord (GhostRow (worker liberGo))))
  ,("ambiguous liberate worker still ghost-refuses",
      run expected (document [goTop]) (record [row goTop 7, row liberGo 8])
        [tuple goTop 7 OutsideNativeIR, tuple liberGo 8 AmbiguousLanes]
        == RefuseAuto (BadRecord (GhostRow (worker liberGo))))
  ,("two-level sat with forged loop still ghost-refuses",
      run expected (nestedLoopDoc dsTop "foo")
        (record [row dsTop 7, row evilDsSat 8])
        [tuple dsTop 7 OutsideNativeIR, tuple evilDsSat 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker evilDsSat))))
  ,("two-level sat with forged owner still ghost-refuses",
      run expected (nestedLoopDoc dsTop "foo")
        (record [row dsTop 7, row fooEvilSat 8])
        [tuple dsTop 7 OutsideNativeIR, tuple fooEvilSat 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker fooEvilSat))))
  ,("digit-suffixed two-level sat still ghost-refuses",
      run expected (nestedLoopDoc dsTop "foo")
        (record [row dsTop 7, row fooDsSat0 8])
        [tuple dsTop 7 OutsideNativeIR, tuple fooDsSat0 8 OutsideNativeIR]
        == RefuseAuto (BadRecord (GhostRow (worker fooDsSat0))))
  ,("selectable two-level sat still ghost-refuses",
      run expected (nestedLoopDoc dsTop "foo")
        (record [row dsTop 7, row fooDsSat 8])
        [tuple dsTop 7 OutsideNativeIR
        ,tuple fooDsSat 8 (UniqueAdmitted (plan fooDsSat 8))]
        == RefuseAuto (BadRecord (GhostRow (worker fooDsSat))))
  ]

report :: [(String,Bool)] -> IO ()
report checks = do
  let failures = [name | (name,ok) <- checks, not ok]
  mapM_ (hPutStrLn stderr . ("FAIL " ++)) failures
  if null failures then putStrLn ("NativePlanAutoCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> report (positiveChecks ++ [("decode " ++ name,isDecodeRefused raw) | (name,raw) <- badRecords]
      ++ decisionChecks ++ fieldEvidenceChecks ++ schema2Checks ++ pairChecks
      ++ derivedChecks ++ hofspecChecks ++ tableOrdinalChecks ++ liftedChecks ++ optimizerChecks
      ++ workerSpecChecks ++ ghostRow182Checks)
    ["--field-document-only",path,docSha] -> do
      raw <- readFile path
      case parseJson raw of
        Left why -> hPutStrLn stderr ("field document parse failed: " ++ why) >> exitFailure
        Right doc -> report (realFieldChecks docSha doc)
    _ -> hPutStrLn stderr "usage: NativePlanAutoCheck [--field-document-only DOC DOC_SHA256]" >> exitFailure
