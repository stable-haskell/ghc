-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks of the real pure projector. Synthetic documents omit
-- the outer canonical/schema/header/semantic prerequisite deliberately.
-- They are not frontend captures or native expected stdout. The separate
-- fixture's exact 2CASE-3OP shape and native/JAR behavior remain unqualified.
-- Build with pinned GHC -Wall -Werror -hide-all-packages -package base and
-- the existing plan-model/jstg-reader/jstg-lowerer/worker-encoder -i paths.
module Main (main) where

import Data.Int (Int64)
import IntChainThree (projectChainThreePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawThree" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, outer, inner, global :: JVal
first = local "x" "0"
second = local "y" "0"
outer = local "rawThree_sat" "0"
inner = local "rawThree_sat" "1"
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawThree"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

binary :: String -> [JVal] -> JVal
binary name args = JObj [("e", JStr "op"), ("args", JArr args),
  ("op", JObj [("k", JStr "primop"), ("name", JStr name)]), ("result_reps", JArr [JStr "int"])]

strict :: JVal -> JVal -> JVal -> JVal
strict binder scrut tailValue = JObj [("e", JStr "case"), ("scrut", scrut), ("binder", arg binder),
  ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "int")]),
  ("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr []), ("rhs", tailValue)]])]

document :: JVal -> JVal
document body = JObj [("bindings", JArr [JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"), ("ccs", JStr "dont-care"),
      ("free", JArr []), ("args", JArr [arg first, arg second]), ("type_reps", JArr [JStr "int"]),
      ("body", body)])]])]

chain :: String -> String -> String -> JVal
chain a b c = document (strict outer (binary a [var first, var second])
  (strict inner (binary b [var outer, var first]) (binary c [var inner, var second])))

base :: JVal
base = chain "+#" "*#" "-#"

data Step = Key String | Index Int

-- Missing mutation paths leave the positive unchanged, making a negative
-- assertion fail instead of accidentally manufacturing a refusal.
alter :: [Step] -> (JVal -> JVal) -> JVal -> JVal
alter [] change value = change value
alter (Key name : rest) change (JObj fields) = JObj
  [(key, if key == name then alter rest change value else value) | (key, value) <- fields]
alter (Index index : rest) change (JArr values) = JArr
  [if i == index then alter rest change value else value | (i, value) <- zip [0 ..] values]
alter _ _ value = value

put :: String -> JVal -> JVal -> JVal
put name value (JObj fields) = JObj ((name, value) : filter ((/= name) . fst) fields)
put _ _ value = value

dropKey :: String -> JVal -> JVal
dropKey name (JObj fields) = JObj (filter ((/= name) . fst) fields)
dropKey _ value = value

duplicate :: String -> JVal -> JVal -> JVal
duplicate name value (JObj fields) = JObj ((name, value) : fields)
duplicate _ _ value = value

bindingPath, rhsPath, bodyPath, innerPath, tailPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
innerPath = bodyPath ++ [Key "alts", Index 0, Key "rhs"]
tailPath = innerPath ++ [Key "alts", Index 0, Key "rhs"]

project :: JVal -> Either String Plan
project = projectChainThreePlan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

expectedCode :: [Op] -> Op -> [Op] -> Op -> [Op] -> Op -> [Op]
expectedCode a ao b bo c co =
  [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
    OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4]
  ++ a ++ [ao, OLStore 6] ++ b ++ [bo, OLStore 8] ++ c ++ [co, OLStore 10]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 10, OLAStore, OLdcInt 2, OIReturn]

operators :: [(String, Op, Int64 -> Int64 -> Int64)]
operators = [("+#", OLAdd, (+)), ("-#", OLSub, (-)), ("*#", OLMul, (*))]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical triple " ++ a ++ b ++ c, accepted (chain a b c) (\plan ->
      pCode plan == expectedCode [OLLoad 2, OLLoad 4] ao [OLLoad 6, OLLoad 2] bo [OLLoad 8, OLLoad 4] co
        && length (pCode plan) == 30 && roundTrip plan))
  | (a, ao, _) <- operators, (b, bo, _) <- operators, (c, co, _) <- operators]
  ++ [ ("exact slots and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong,
            SlotDecl 8 2 TyLong, SlotDecl 10 2 TyLong]
            && pReserved plan == exactReserved && pMethod plan == MethodRef "hs/main/Main" "b7"
            && pWorker plan == WorkerIdent "main" "Main" "rawThree" "v"
            && pDocHash plan == docHash && pSrcHash plan == sourceHash
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     , ("tail sees both case binders", accepted (document (strict outer (binary "+#" [var first, var second])
          (strict inner (binary "*#" [var outer, var first]) (binary "-#" [var outer, var inner]))))
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 4] OLAdd [OLLoad 6, OLLoad 2] OLMul [OLLoad 6, OLLoad 8] OLSub))
     , ("subtraction source order", accepted (document (strict outer (binary "-#" [var second, var first])
          (strict inner (binary "-#" [var first, var outer]) (binary "-#" [var second, var inner]))))
          (\plan -> pCode plan == expectedCode [OLLoad 4, OLLoad 2] OLSub [OLLoad 2, OLLoad 6] OLSub [OLLoad 4, OLLoad 8] OLSub))
     , ("unused intermediates still computed", accepted (document (strict outer (binary "+#" [var first, var second])
          (strict inner (binary "*#" [var first, var second]) (binary "-#" [var first, var second]))))
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 4] OLAdd [OLLoad 2, OLLoad 4] OLMul [OLLoad 2, OLLoad 4] OLSub))
     , ("canonical literal endpoints and zero", accepted (document
          (strict outer (binary "+#" [lit "-9223372036854775808", lit "9223372036854775807"])
            (strict inner (binary "*#" [var outer, lit "-1"]) (binary "-#" [lit "0", var inner])))) roundTrip)
     , ("different names may share ordinal zero", accepted (document (strict outer (binary "+#" [var first, var second])
          (strict (local "other" "0") (binary "*#" [var outer, var first])
            (binary "-#" [var (local "other" "0"), var second])))) roundTrip)
     , ("key order irrelevant", accepted (reverseObjects base) roundTrip)
     , ("internal global ordinal selectable", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     , ("bind group selectable", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [binding])]])]) roundTrip)
     ]
  where
    binding = case base of JObj [("bindings", JArr [value])] -> value; _ -> JNull
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Interpret just the three emitted arithmetic fragments. This Int64 unit
-- model pins wrap/order but is not native execution or fixture stdout.
modelResult :: Plan -> Int64 -> Int64 -> Either String Int64
modelResult plan x y = case drop 11 (pCode plan) of
  al : ar : ao : OLStore 6 : bl : br : bo : OLStore 8 : cl : cr : co : OLStore 10 : _ -> do
    a <- calc [(2,x),(4,y)] al ar ao
    b <- calc [(2,x),(4,y),(6,a)] bl br bo
    calc [(2,x),(4,y),(6,a),(8,b)] cl cr co
  _ -> Left "unexpected three-operation fragment"
  where
    calc env l r op = do
      a <- leaf env l
      b <- leaf env r
      case op of OLAdd -> Right (a+b); OLSub -> Right (a-b); OLMul -> Right (a*b); _ -> Left "unexpected op"
    leaf env (OLLoad slot) = maybe (Left "uninitialized model slot") Right (lookup slot env)
    leaf _ (OLdcLong number) = Right (fromInteger number)
    leaf _ _ = Left "unexpected operand"

modelChecks :: [(String, Bool)]
modelChecks =
  [("wrap triple " ++ a ++ b ++ c ++ show (x,y), accepted (chain a b c)
      (\plan -> modelResult plan x y == Right (cf (bf (af x y) x) y)))
  | (a, _, af) <- operators, (b, _, bf) <- operators, (c, _, cf) <- operators, (x,y) <- samples]
  where
    samples :: [(Int64, Int64)]
    samples = [(7,2),(2,7),(7,7),(-3,5),(5,-3),(0,-1),(-1,0),
      (minBound,maxBound),(maxBound,minBound),(minBound,minBound),(maxBound,maxBound),(0,0)]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("non-object document", JNull)
  , ("missing worker", JObj [("bindings", JArr [])])
  , ("ambiguous worker", alter [Key "bindings"] (\v -> case v of JArr [a] -> JArr [a,a]; _ -> v) base)
  , ("different ordinals still ambiguous", alter [Key "bindings"] (\v -> case v of
      JArr [a] -> JArr [a,alter [Key "binder",Key "id"] (put "ord" (JNum "1")) a]; _ -> v) base)
  , ("nested worker is not top-level", alter [Key "bindings"] (\v -> case v of
      JArr [a] -> JArr [JObj [("body",a)]]; _ -> v) base)
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate rhs", alter bindingPath (duplicate "rhs" JNull) base)
  , ("duplicate formal identities", alter (rhsPath ++ [Key "args"]) (const (JArr [arg first,arg first])) base)
  , ("one formal", alter rhsPath (put "args" (JArr [arg first])) base)
  , ("three formals", alter rhsPath (put "args" (JArr [arg first,arg second,arg outer])) base)
  , ("capture", alter rhsPath (put "free" (JArr [first])) base)
  , ("not closure", alter rhsPath (put "kind" (JStr "con")) base)
  , ("top closure raw reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int"])) base)
  , ("missing free annotation", alter rhsPath (dropKey "free") base)
  , ("formal ordinal missing", alter (rhsPath ++ [Key "args",Index 0,Key "id"]) (dropKey "ord") base)
  , ("outer binder use before bind", setOuterOperand outer)
  , ("inner binder escapes into outer scrutinee", setOuterOperand inner)
  , ("inner binder use before bind", alter (innerPath ++ [Key "scrut",Key "args",Index 0]) (const (var inner)) base)
  , ("dangling inner reference", alter (tailPath ++ [Key "args",Index 0]) (const (var (local "future" "0"))) base)
  , ("inner aliases outer", alter (innerPath ++ [Key "binder"]) (const (arg outer)) base)
  , ("missing inner case (old chain)", alter innerPath (const (binary "-#" [var outer,var second])) base)
  , ("direct arithmetic old family", document (binary "+#" [var first,var second]))
  , ("extra third case", alter tailPath (const (strict (local "third" "0")
      (binary "+#" [var inner,var first]) (binary "-#" [var inner,var second]))) base)
  ]
  ++ [("nonreentrant " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable","single-entry","jumped-to","unknown"]]
  ++ [("case aliases formal " ++ show (level,n), alter (path ++ [Key "binder"]) (const (arg ident)) base)
      | (level,path) <- cases, (n,ident) <- [(0::Int,first),(1,second)]]
  ++ [("case malformed " ++ level ++ label, alter path change base)
      | (level,path) <- cases, (label,change) <- caseChanges]
  ++ [("case binder rep " ++ level ++ rep, alter (path ++ [Key "binder"]) (put "reps" (JArr [JStr rep])) base)
      | (level,path) <- cases, rep <- ["lifted","word","int64","void"]]
  ++ [("case missing " ++ level ++ key, alter path (dropKey key) base)
      | (level,path) <- cases, key <- ["scrut","binder","alt_type","alts"]]
  ++ [("case ordinal " ++ level ++ ordinal, alter (path ++ [Key "binder",Key "id"]) (put "ord" (JNum ordinal)) base)
      | (level,path) <- cases, ordinal <- ["-1","01","2147483648","1.0",""]]
  ++ [("op shape " ++ level ++ tag, alter path (put "e" (JStr tag)) base)
      | (level,path) <- operations, tag <- ["case","let","let-no-escape","app","tick","lit"]]
  ++ [("unsupported op " ++ level ++ name, alter (path ++ [Key "op"]) (put "name" (JStr name)) base)
      | (level,path) <- operations, name <- ["<#","==#","quotInt#","plusWord#","negateInt#"]]
  ++ [("bad op " ++ level ++ label, alter path change base)
      | (level,path) <- operations, (label,change) <- opChanges]
  ++ [("identity near miss " ++ level ++ key, alter (path ++ [Key "args",Index 0,Key "var"]) (put key value) base)
      | (level,path) <- operations, (key,value) <-
          [("entity",JStr "constructor"),("module",JStr "Other"),("name",JStr "other"),
           ("ns",JStr "d"),("unit",JStr "other"),("ord",JNum "9"),("parent",JStr "other")]]
  ++ [("malformed literal " ++ level ++ show digits,
        alter (path ++ [Key "args",Index 0]) (const (lit digits)) base)
      | (level,path) <- operations, digits <- ["","-","+1","01","-0","1.0","1e2","--1",
          "9223372036854775808","-9223372036854775809",replicate 100 '9',"\x0661"]]
  ++ [("formal rep " ++ rep, alter (rhsPath ++ [Key "args",Index 0]) (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted","word","int64","void"]]
  ++ [("wrong wanted identity " ++ key, alter (bindingPath ++ [Key "binder",Key "id"]) (put key (JStr "other")) base)
      | key <- ["entity","module","name","ns","unit"]]
  where
    setOuterOperand ident = alter (bodyPath ++ [Key "scrut",Key "args",Index 0]) (const (var ident)) base
    cases = [("outer",bodyPath),("inner",innerPath)]
    operations = [("outer",bodyPath ++ [Key "scrut"]),("inner",innerPath ++ [Key "scrut"]),("tail",tailPath)]
    caseChanges =
      [("not case",put "e" (JStr "op")),("no alternatives",put "alts" (JArr [])),
       ("two alternatives",alter [Key "alts"] (\v -> case v of JArr [a] -> JArr [a,a]; _ -> v)),
       ("wrong alt type",put "alt_type" (JObj [("t",JStr "prim"),("rep",JStr "word")])),
       ("non-primitive alt type",put "alt_type" (JObj [("t",JStr "alg"),("rep",JStr "int")])),
       ("non-default",alter [Key "alts",Index 0,Key "con"] (put "c" (JStr "lit"))),
       ("alt binders",alter [Key "alts",Index 0] (put "binders" (JArr [arg outer]))),
       ("extra constructor field",alter [Key "alts",Index 0,Key "con"] (put "id" outer)),
       ("missing ordinal",alter [Key "binder",Key "id"] (dropKey "ord")),
       ("string ordinal",alter [Key "binder",Key "id"] (put "ord" (JStr "0"))),
       ("qualified binder",alter [Key "binder",Key "id"] (put "unit" (JStr "main") . put "module" (JStr "Main"))),
       ("zero binder reps",alter [Key "binder"] (put "reps" (JArr []))),
       ("multi binder reps",alter [Key "binder"] (put "reps" (JArr [JStr "int",JStr "int"]))),
       ("duplicate binder key",duplicate "binder" (arg outer))]
    opChanges =
      [("wrong reps",put "result_reps" (JArr [JStr "word"])),("empty reps",put "result_reps" (JArr [])),
       ("multi reps",put "result_reps" (JArr [JStr "int",JStr "int"])),
       ("one arg",put "args" (JArr [var first])),("three args",put "args" (JArr [var first,var second,lit "1"])),
       ("foreign",alter [Key "op"] (put "k" (JStr "foreign"))),
       ("two operand fields",alter [Key "args",Index 0] (put "lit" JNull)),
       ("non-int literal",alter [Key "args",Index 0] (const
          (alter [Key "lit"] (put "type" (JStr "word")) (lit "1")))),
       ("duplicate operand identity",alter [Key "args",Index 0,Key "var"] (duplicate "ord" (JNum "0")))]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bank mapping " ++ show (x,y), refused (projectChainThreePlan wanted
      (method {msBankX=x,msBankY=y}) docHash sourceHash base))
  | (x,y) <- [(-1,1),(0,-1),(1,0),(0,0),(1,1),(0,2),(2147483648,1)]]
  ++ [("bad method " ++ name, refused (projectChainThreePlan wanted (method {msName=name}) docHash sourceHash base))
      | name <- ["","b","b-1","bnotdigits","b\x0661"]]
  ++ [("bad doc hash " ++ hash, refused (projectChainThreePlan wanted method hash sourceHash base))
      | hash <- ["",replicate 63 'a',replicate 65 'a',replicate 64 'z']]
  ++ [("bad source hash",refused (projectChainThreePlan wanted method docHash "bad" base)),
      ("wrong namespace",refused (projectChainThreePlan (wanted {wwNs="d"}) method docHash sourceHash base)),
      ("bad owner",refused (projectChainThreePlan wanted (method {msOwner="java/lang/Object"}) docHash sourceHash base))]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisite",False)]
  Right plan ->
    [("overlap",refused (validatePlan (plan {pSlots=pSlots plan ++ [SlotDecl 11 2 TyLong]}))),
     ("slot cap",refused (validatePlan (plan {pSlots=pSlots plan ++ [SlotDecl 16 2 TyLong]}))),
     ("split category",refused (validatePlan (plan {pSlots=SlotDecl 2 1 TyLong : drop 1 (pSlots plan)}))),
     ("upper half",refused (validatePlan (plan {pCode=map (\op -> if op==OLLoad 6 then OLLoad 7 else op) (pCode plan)}))),
     ("instruction cap",refused (validatePlan (plan {pCode=pCode plan ++ replicate limitMaxInstructions OIReturn})))]
    ++ [("missing definite store " ++ show slot,refused (validatePlan (plan {pCode=filter (/= OLStore slot) (pCode plan)})))
       | slot <- [2,4,6,8,10]]

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks ++ [(name,refused (project doc)) | (name,doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks
      failures = [name | (name,passed) <- checks, not passed]
  mapM_ (\(name,passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures then putStrLn ("IntChainThreeCheck: " ++ show (length checks) ++ " checks passed") else exitFailure
