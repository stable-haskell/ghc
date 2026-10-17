-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure projection checks. Synthetic documents test admission only;
-- they are NOT frontend captures or native/JAR qualification. The independent
-- Int64 model checks condition complement, operand order and arithmetic wrap.
-- The real fixture has no golden: a fresh pinned native run must supply it.
module Main (main) where

import Data.Int (Int64)
import IntOrderCase (projectOrderCasePlan, projectNeqCasePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawCase" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

xid, yid, cid, gid :: JVal
xid = local "x" "0"
yid = local "y" "0"
cid = local "condition" "0"
gid = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawCase"), ("ns", JStr "v"), ("unit", JStr "main")]

var, binder, app :: JVal -> JVal
var ident = JObj [("var", ident)]
binder ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]
app ident = JObj [("e", JStr "app"), ("fun", ident), ("args", JArr [])]

lit :: String -> JVal
lit digits = JObj [("lit", JObj [("l", JStr "number"),
  ("type", JStr "int"), ("value", JStr digits)])]

op :: String -> [JVal] -> JVal
op name values = JObj [("e", JStr "op"), ("op", JObj
  [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr values),
  ("result_reps", JArr [JStr "int"])]

alt :: Bool -> JVal -> JVal
alt truth armBody = JObj [("con", if truth then JObj
  [("c", JStr "lit"), ("lit", JObj [("l", JStr "number"),
    ("type", JStr "int"), ("value", JStr "1")])]
  else JObj [("c", JStr "default")]), ("binders", JArr []), ("rhs", armBody)]

document :: String -> String -> String -> JVal
document name yes no = JObj [("bindings", JArr [JObj
  [("binder", JObj [("id", gid), ("reps", JArr [JStr "lifted"])]),
   ("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
     ("free", JArr []), ("args", JArr [binder xid, binder yid]),
     ("type_reps", JArr [JStr "int"]), ("body", JObj
       [("e", JStr "case"), ("scrut", op name [var xid, var yid]),
        ("binder", binder cid), ("alt_type", JObj
          [("t", JStr "prim"), ("rep", JStr "int")]),
        ("alts", JArr [alt True (op yes [var xid, var yid]),
                       alt False (op no [var xid, var yid])])])])]])]

base :: JVal
base = document "<=#" "-#" "*#"

sat :: JVal -> JVal -> JVal -> JVal
sat ident calculation inner = JObj [("e",JStr "case"), ("scrut",calculation),
  ("binder",binder ident), ("alt_type",JObj [("t",JStr "prim"),("rep",JStr "int")]),
  ("alts",JArr [alt False inner])]

satArm :: JVal
satArm = sat (local "z" "0") (op "+#" [var xid,var yid])
  (op "-#" [var (local "z" "0"),var yid])

-- Inlining this strict arithmetic chain exceeds the unchanged lowerer's
-- slot/instruction limits; it must not return a partially admitted spec.
oversizedArm :: JVal
oversizedArm = foldr step (app (local "z3" "0")) ([0..3] :: [Int])
  where
    step n inner = sat (local ("z" ++ show n) "0")
      (op "*#" [if n == 0 then var xid else var (local ("z" ++ show (n-1)) "0"),var yid]) inner

-- Missing mutation paths fail the check instead of manufacturing a refusal.
data Step = Key String | Index Int deriving (Show)

change :: [Step] -> (JVal -> JVal) -> JVal -> JVal
change [] f value = f value
change (Key key : rest) f (JObj fields)
  | length [() | (name, _) <- fields, name == key] == 1 = JObj
      [(name, if name == key then change rest f value else value) | (name, value) <- fields]
change (Index n : rest) f (JArr values) | n >= 0 && n < length values =
  JArr [if i == n then change rest f v else v | (i,v) <- zip [0..] values]
change path _ _ = error ("missing mutation site: " ++ show path)

set :: [Step] -> JVal -> JVal -> JVal
set path value = change path (const value)

put :: String -> JVal -> JVal -> JVal
put key value (JObj fields) = JObj ((key,value) : filter ((/= key) . fst) fields)
put _ _ _ = error "put expects object"

entry, rhs, body, scrut, firstArg, operand, yesArm :: [Step]
entry = [Key "bindings", Index 0]
rhs = entry ++ [Key "rhs"]
body = rhs ++ [Key "body"]
scrut = body ++ [Key "scrut"]
firstArg = rhs ++ [Key "args", Index 0]
operand = scrut ++ [Key "args", Index 0]
yesArm = body ++ [Key "alts", Index 0, Key "rhs"]

project :: String -> JVal -> Either String MvpSpec
project name = (if name == "/=#" then projectNeqCasePlan else projectOrderCasePlan)
  wanted method docHash sourceHash

lower :: String -> MvpSpec -> Either String Plan
lower name = if name == "/=#" then lowerEqualWorker else lowerMvpWorker

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused _ = False

roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

-- Inspect the source-preserving spec AND the actual lowered branch/ABI.
admitted :: String -> JVal -> (MvpSpec -> Plan -> Bool) -> Bool
admitted name doc predicate = case project name doc of
  Left _ -> False
  Right spec -> case lower name spec of
    Left _ -> False
    Right plan -> validatePlan plan == Right () && roundTrip plan && predicate spec plan

branchShape :: String -> Plan -> Bool
branchShape name plan = take 11 (pCode plan) ==
  [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
   OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4]
  && take 2 (drop 13 (pCode plan)) ==
    [OLCmp, if name == "/=#" then OIfeq "l_then" else OIflt "l_then"]
  && reverse (take 7 (reverse (pCode plan))) ==
    [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

leaf :: Int64 -> Int64 -> Operand -> Int64
leaf x _ (OArg ArgX) = x
leaf _ y (OArg ArgY) = y
leaf _ _ (OLit value) = read value

arithmetic :: Int64 -> Int64 -> Arith -> Int64
arithmetic x y (ALeaf value) = leaf x y value
arithmetic x y (AAdd a b) = arithmetic x y a + arithmetic x y b
arithmetic x y (ASub a b) = arithmetic x y a - arithmetic x y b
arithmetic x y (AMul a b) = arithmetic x y a * arithmetic x y b

model :: String -> MvpSpec -> Int64 -> Int64 -> Int64
model name spec x y = arithmetic x y (if taken then specThen spec else specElse spec)
  where
    (a,b) = specCond spec
    taken = if name == "/=#" then leaf x y a == leaf x y b else leaf x y a < leaf x y b

sourceResult :: String -> String -> String -> Int64 -> Int64 -> Int64
sourceResult name yes no x y = calculate (if truth then yes else no)
  where
    truth = case name of "<=#" -> x <= y; ">=#" -> x >= y; "/=#" -> x /= y; _ -> False
    calculate "+#" = x + y
    calculate "-#" = x - y
    calculate "*#" = x * y
    calculate _ = error "test arithmetic"

samples :: [(Int64,Int64)]
samples = [(7,2),(2,7),(7,7),(-3,5),(5,-3),(0,-1),(-1,0),
  (minBound,maxBound),(maxBound,minBound),(minBound,minBound),(maxBound,maxBound),(0,0)]

truthChecks :: [(String,Bool)]
truthChecks = [("signed wrap " ++ show (name,yes,no,x,y),
  admitted name (document name yes no) (\spec plan -> branchShape name plan
    && model name spec x y == sourceResult name yes no x y))
  | name <- ["<=#",">=#","/=#"], yes <- ["+#","-#","*#"], no <- ["+#","-#","*#"], (x,y) <- samples]

positiveChecks :: [(String,Bool)]
positiveChecks = [("exact normalization " ++ name, admitted name (document name "-#" "*#")
  (\spec plan -> specCond spec == condition && specThen spec == AMul ax ay
    && specElse spec == ASub ax ay && pDocHash plan == docHash && pSrcHash plan == sourceHash
    && pMethod plan == MethodRef "hs/main/Main" "b7" && branchShape name plan))
  | (name,condition) <- [("<=#",(OArg ArgY,OArg ArgX)),(">=#",(OArg ArgX,OArg ArgY)),("/=#",(OArg ArgX,OArg ArgY))]]
  ++ [("alternative order " ++ name, admitted name
      (change (body ++ [Key "alts"]) reverseArray (document name "-#" "*#")) (\_ _ -> True))
      | name <- ["<=#",">=#","/=#"]]
  ++ [("same name different ord", admitted "<=#" sameName (\_ _ -> True))
     ,("identity key order", admitted "<=#" (change (operand ++ [Key "var"]) reverseObject base) (\_ _ -> True))
     ,("literal endpoints", admitted "<=#" (set (scrut ++ [Key "args"])
        (JArr [lit "-9223372036854775808",lit "9223372036854775807"]) base)
        (\spec _ -> specCond spec == (OLit "9223372036854775807",OLit "-9223372036854775808")))
     ,("global ordinal", admitted "<=#" (change (entry ++ [Key "binder",Key "id"])
        (put "ord" (JNum "7")) base) (\_ _ -> True))]
  ++ [("strict sat scope", admitted "<=#" (set yesArm satArm base)
        (\spec _ -> model "<=#" spec 2 7 == 2))]
  where
    ax = ALeaf (OArg ArgX); ay = ALeaf (OArg ArgY)
    sameName = set (rhs ++ [Key "args",Index 1,Key "id"]) (local "x" "1")
      (set (scrut ++ [Key "args",Index 1,Key "var"]) (local "x" "1")
        (set (yesArm ++ [Key "args",Index 1,Key "var"]) (local "x" "1")
          (set (body ++ [Key "alts",Index 1,Key "rhs",Key "args",Index 1,Key "var"]) (local "x" "1") base)))
    reverseArray (JArr values) = JArr (reverse values)
    reverseArray _ = error "expected array"
    reverseObject (JObj fields) = JObj (reverse fields)
    reverseObject _ = error "expected object"

negativeDocuments :: [(String,JVal)]
negativeDocuments =
  [("direct body", set body (op "<=#" [var xid,var yid]) base)
  ,("capture", set (rhs ++ [Key "free"]) (JArr [xid]) base)
  ,("thunk", set (rhs ++ [Key "update"]) (JStr "updatable") base)
  ,("rhs constructor", set (rhs ++ [Key "kind"]) (JStr "con") base)
  ,("one formal", set (rhs ++ [Key "args"]) (JArr [binder xid]) base)
  ,("three formals", set (rhs ++ [Key "args"]) (JArr [binder xid,binder yid,binder cid]) base)
  ,("duplicate formals", set (rhs ++ [Key "args",Index 1]) (binder xid) base)
  ,("word formal", set (firstArg ++ [Key "reps"]) (JArr [JStr "word"]) base)
  ,("word result", set (rhs ++ [Key "type_reps"]) (JArr [JStr "word"]) base)
  ,("wrong top rep", set (entry ++ [Key "binder",Key "reps"]) (JArr [JStr "int"]) base)
  ,("wrong scrut rep", set (scrut ++ [Key "result_reps"]) (JArr [JStr "word"]) base)
  ,("wrong binder rep", set (body ++ [Key "binder",Key "reps"]) (JArr [JStr "word"]) base)
  ,("case captures formal identity", set (body ++ [Key "binder",Key "id"]) xid base)
  ,("case binder used in condition", set operand (var cid) base)
  ,("case binder used in arm", set yesArm (app cid) base)
  ,("out of scope arm", set yesArm (app (local "absent" "0")) base)
  ,("ordinal decoy", set (operand ++ [Key "var",Key "ord"]) (JNum "1") base)
  ,("missing ordinal", change (operand ++ [Key "var"]) removeOrd base)
  ,("qualified local", change (operand ++ [Key "var"]) (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  ,("unknown identity parent", change (operand ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
  ,("noncanonical ord", set (firstArg ++ [Key "id",Key "ord"]) (JNum "01") base)
  ,("nonleaf condition", set operand (op "+#" [var xid,var yid]) base)
  ,("extra operand key", change operand (put "extra" JNull) base)
  ,("one scrut argument", set (scrut ++ [Key "args"]) (JArr [var xid]) base)
  ,("foreign op", set (scrut ++ [Key "op",Key "k"]) (JStr "foreign") base)
  ,("zero truth tag", set (body ++ [Key "alts",Index 0,Key "con",Key "lit",Key "value"]) (JStr "0") base)
  ,("missing alt", change (body ++ [Key "alts"]) onlyFirst base)
  ,("duplicate alt", change (body ++ [Key "alts"]) duplicateFirst base)
  ,("alt binder", set (body ++ [Key "alts",Index 0,Key "binders"]) (JArr [binder cid]) base)
  ,("algebraic case", set (body ++ [Key "alt_type",Key "t"]) (JStr "alg") base)
  ,("call", set yesArm (put "args" (JArr [var xid]) (app xid)) base)
  ,("unsupported arm", set yesArm (op "quotInt#" [var xid,var yid]) base)
  ,("tick", set yesArm (JObj [("e",JStr "tick")]) base)
  ,("negative zero", set operand (lit "-0") base)
  ,("out of int64", set operand (lit "9223372036854775808") base)
  ,("too long literal", set operand (lit (replicate 100 '1')) base)
  ,("depth bound", change entry (put "ignored" (foldr (\_ v -> JArr [v]) JNull ([1..65] :: [Int]))) base)
  ,("node bound", change entry (put "ignored" (JArr (replicate 16384 JNull))) base)
  ,("ambiguous worker", change [Key "bindings"] duplicateFirst base)
  ,("duplicate document key", duplicateKey base)]
  ++ [("sat self reference", set yesArm (sat (local "z" "0")
        (op "+#" [var (local "z" "0"),var yid]) (app (local "z" "0"))) base)
     ,("sat identity capture", set yesArm (sat xid (op "+#" [var xid,var yid]) (app xid)) base)
     ,("physical limits", set yesArm oversizedArm base)]
  where
    removeOrd (JObj fields) = JObj (filter ((/= "ord") . fst) fields)
    removeOrd _ = error "expected identity"
    onlyFirst (JArr (a:_)) = JArr [a]
    onlyFirst _ = error "expected alts"
    duplicateFirst (JArr (a:values)) = JArr (a:a:values)
    duplicateFirst _ = error "expected nonempty array"
    duplicateKey (JObj fields) = JObj (fields ++ fields)
    duplicateKey _ = error "expected document"

refusalChecks :: [(String,Bool)]
refusalChecks = [(lane ++ " " ++ name,refused (project lane (retag lane doc)))
    | lane <- ["<=#","/=#"], (name,doc) <- negativeDocuments]
  ++ [("old/unrelated case " ++ name, refused (project "<=#" (document name "+#" "-#")))
      | name <- ["<#",">#","==#","/=#","+#","eqWord#"]]
  ++ [("neq refuses order/old " ++ name, refused (project "/=#" (document name "+#" "-#")))
      | name <- ["<=#",">=#","<#",">#","==#"]]
  ++ [("method/bank " ++ show bad, refused (projectOrderCasePlan wanted bad docHash sourceHash base))
      | bad <- [method {msBankX = 1},method {msBankY = 0},method {msBankX = -1},
          method {msBankY = 2147483648},method {msOwner = "Main"},method {msName = "bwrong"}]]
  ++ [("hash " ++ show (a,b), refused (projectOrderCasePlan wanted method a b base))
      | (a,b) <- [("",sourceHash),(docHash,"bad"),(replicate 64 'z',sourceHash)]]
  where
    -- Only synthetic controls are retagged; actual input documents are never
    -- rewritten by the projector. Preserve every malformed mutation intact.
    retag lane (JStr "<=#") = JStr lane
    retag lane (JObj fields) = JObj [(k,retag lane v) | (k,v) <- fields]
    retag lane (JArr values) = JArr (map (retag lane) values)
    retag _ value = value

main :: IO ()
main = do
  let checks = positiveChecks ++ truthChecks ++ refusalChecks
      failures = [name | (name,ok) <- checks, not ok]
  mapM_ (hPutStrLn stderr . ("FAIL " ++)) failures
  if null failures then putStrLn ("IntOrderCaseCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
