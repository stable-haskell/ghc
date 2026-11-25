-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic typed-Ast admission and physical-transfer controls. These are
-- not captured JSTG, a final Codegen context, or native differential evidence.
-- The actual source fixture and fresh DEFAULT/App shape remain unqualified.
module Main (main) where

import Data.Int (Int64)
import IntTailCall (projectIntTailCallPlan)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "use" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
global :: String -> Maybe Integer -> AstIdent
global name ordinal = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing ordinal
local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
callerID, calleeID, xID, qID, sumID :: AstIdent
callerID = global "use" (Just 0)
calleeID = global "divide3" Nothing
xID = local "x" 0
qID = local "q" 0
sumID = local "sum" 0
intBinder :: AstIdent -> AstBinder
intBinder identity = AstBinder identity [AstRep "int"] Nothing
literal :: String -> AstArg
literal = AstLitArg . NumberLiteral "int"
binary :: String -> AstArg -> AstArg -> AstExpr
binary name a b = AstOp (PrimOp name) [a,b] [AstRep "int"] Nothing
callerBody, calleeBody :: AstExpr
callerBody = AstCase (binary "+#" (AstVar xID) (literal "2")) (intBinder sumID)
  (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] (AstApp calleeID [AstVar sumID])]
calleeBody = binary "quotInt#" (AstVar qID) (literal "3")
closure :: AstIdent -> AstExpr -> AstRhs
closure arg expression = AstClosure "reentrant" "dont-care" [] [intBinder arg]
  expression (Just [AstRep "int"]) Nothing
top :: AstIdent -> AstRhs -> AstItem
top identity rhs = AstBindGroup False
  [AstBind (AstBinder identity [AstRep "lifted"] (Just False)) rhs]
base :: AstDoc
base = AstDoc "2.2-draft" "main" "Main" []
  [top callerID (closure xID callerBody), top calleeID (closure qID calleeBody)] [] [] []
target :: TargetBinding
target = TargetBinding "binding" "main" "Main" "divide3" "v" Nothing Nothing
  (MethodRef "hs/main/Main" "b9") "hs/main/Main.class"
lookupExact :: AstIdent -> Either String TargetBinding
lookupExact identity
  | identity == calleeID = Right target
  | otherwise = Left "lookup did not receive the exact original App identity"
project :: AstDoc -> Either String Plan
project = projectIntTailCallPlan wanted method docHash sourceHash lookupExact
refused :: Either String a -> Bool
refused (Left reason) = not (null reason)
refused (Right _) = False
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc check = case project doc of
  Right plan -> validatePlan plan == Right () && check plan
  Left _ -> False

mapBinding :: AstIdent -> (AstBinder -> AstRhs -> (AstBinder, AstRhs)) -> AstDoc -> AstDoc
mapBinding selected change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) = AstBindGroup recursive (map binding binds)
    item other = other
    binding (AstBind binder rhs)
      | binderIdent binder == selected = let (newBinder, newRhs) = change binder rhs
                                        in AstBind newBinder newRhs
      | otherwise = AstBind binder rhs
changeRhs :: AstIdent -> (AstRhs -> AstRhs) -> AstDoc -> AstDoc
changeRhs identity change = mapBinding identity (\binder rhs -> (binder, change rhs))
bodyDoc :: AstExpr -> AstDoc
bodyDoc expression = changeRhs callerID (const (closure xID expression)) base
calleeDoc :: AstExpr -> AstDoc
calleeDoc expression = changeRhs calleeID (const (closure qID expression)) base
caseDoc :: AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> AstDoc
caseDoc scrut binder kind alts = bodyDoc (AstCase scrut binder kind alts)
sumScrut :: AstExpr
sumScrut = binary "+#" (AstVar xID) (literal "2")
tailExpr :: AstExpr
tailExpr = AstApp calleeID [AstVar sumID]
oneDefault :: [AstAlt]
oneDefault = [AstAlt DefaultAlt [] tailExpr]
recDoc :: AstIdent -> AstDoc
recDoc identity = base {astItems = map item (astItems base)}
  where
    item (AstBindGroup _ [binding@(AstBind binder _)])
      | binderIdent binder == identity = AstBindGroup True [binding]
    item other = other

expectedCode :: [Op]
expectedCode = [OLabel "entry" [0,1],
  OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
  OLLoad 2, OLdcLong 2, OLAdd, OLStore 4,
  OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore,
  OALoad 1, OALoad 0, OGetOwnInfo target, OPutNext, OLdcInt 0, OIReturn]
roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

-- A small independent stack/bank interpreter observes the TRANSFER only.
-- It neither executes Java's callee nor pretends to resolve final Codegen.
data Value = Long Int64 | Small Integer | Fiber | ThisCode | Words | Info TargetBinding
  deriving (Eq, Show)
transfer :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64, TargetBinding, Integer)
transfer plan input sentinel = go (pCode plan) [] [] (input, sentinel) Nothing
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Maybe TargetBinding
      -> Either String (Int64, Int64, TargetBinding, Integer)
    go [] _ _ _ _ = Left "missing terminal return"
    go (op : rest) stack locals banks@(w0,w1) next = case (op, stack) of
      (OLabel "entry" [0,1], []) -> go rest stack locals banks next
      (OALoad 1, _) -> go rest (Fiber : stack) locals banks next
      (OALoad 0, _) -> go rest (ThisCode : stack) locals banks next
      (OGetField, Fiber : more) -> go rest (Words : more) locals banks next
      (OLdcInt n, _) -> go rest (Small n : stack) locals banks next
      (OLdcLong n, _) -> go rest (Long (fromInteger n) : stack) locals banks next
      (OLALoad, Small bank : Words : more) -> case bank of
        0 -> go rest (Long w0 : more) locals banks next
        1 -> go rest (Long w1 : more) locals banks next
        _ -> Left "bank outside independent model"
      (OLStore slot, Long value : more) -> go rest more ((slot,value) : locals) banks next
      (OLLoad slot, _) -> case lookup slot locals of
        Just value -> go rest (Long value : stack) locals banks next
        Nothing -> Left "uninitialized LONG"
      (OLAdd, Long b : Long a : more) -> go rest (Long (a + b) : more) locals banks next
      (OLAStore, Long value : Small bank : Words : more) -> case bank of
        0 -> go rest more locals (value,w1) next
        1 -> go rest more locals (w0,value) next
        _ -> Left "write bank outside independent model"
      (OGetOwnInfo resolved, ThisCode : more) -> go rest (Info resolved : more) locals banks next
      (OPutNext, Info resolved : Fiber : more) -> go rest more locals banks (Just resolved)
      (OIReturn, [Small status]) | null rest -> case next of
        Just resolved -> Right (w0,w1,resolved,status)
        Nothing -> Left "next was never written"
      _ -> Left "unexpected physical instruction or stack shape"

wrapped :: Integer -> Integer
wrapped n = let bits = n `mod` (2 ^ (64 :: Int))
            in if bits >= 2 ^ (63 :: Int) then bits - 2 ^ (64 :: Int) else bits
samples :: [Int64]
samples = [minBound, minBound + 1, minBound + 2, -4, -3, -2, -1, 0, 1, 2, 3,
  maxBound - 2, maxBound - 1, maxBound] ++ [-257 .. 257]
modelChecks :: [(String, Bool)]
modelChecks = [("bank/CONTINUE and wrapped +2 " ++ show input,
  accepted base (\plan -> case transfer plan input (-991) of
    Right (value, untouched, resolved, status) -> toInteger value == wrapped (toInteger input + 2)
      && untouched == -991 && resolved == target && status == 0
    Left _ -> False)) | input <- samples]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("exact layout, bound slots, hashes, gate and codec", accepted base (\plan ->
      pCode plan == expectedCode && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
      && pWorker plan == WorkerIdent "main" "Main" "use" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7"
      && pDocHash plan == docHash && pSrcHash plan == sourceHash
      && aGate (pAdmission plan) == planGateV15 && roundTrip plan)),
   ("macro budget counts 23 expanded instructions", accepted base (\plan ->
      length (pCode plan) == 21 && sum [case op of OGetOwnInfo _ -> 3; _ -> 1 :: Int | op <- pCode plan] == 23)),
   ("same local name, distinct ordinal is fresh", accepted
      (caseDoc sumScrut (intBinder (local "x" 1)) (PrimAlt (AstRep "int"))
        [AstAlt DefaultAlt [] (AstApp calleeID [AstVar (local "x" 1)])]) (const True))]
  ++ [("callee ordinal presence exact " ++ show ordinal,
    let identity = calleeID {identOrdinal = ordinal}
        changedTarget = target {tbOrd = ordinal}
        changedDoc = mapBinding calleeID (\binder rhs -> (binder {binderIdent = identity}, rhs))
          (bodyDoc (AstCase sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
            [AstAlt DefaultAlt [] (AstApp identity [AstVar sumID])]))
        callback actual | actual == identity = Right changedTarget
                        | otherwise = Left "full ordinal identity was changed"
    in case projectIntTailCallPlan wanted method docHash sourceHash callback changedDoc of
      Right plan -> roundTrip plan
      Left _ -> False) | ordinal <- [Nothing, Just 0, Just 2147483647]]

refusalDocs :: [(String, AstDoc)]
refusalDocs =
  [("wrong version", base {astVersion = "2.1"}), ("wrong declaring unit", base {astUnit = "other"}),
   ("wrong declaring module", base {astModule = "Other"}),
   ("recursive caller group", recDoc callerID), ("recursive callee group", recDoc calleeID),
   ("duplicate caller", base {astItems = astItems base ++ [top callerID (closure xID callerBody)]}),
   ("same four caller fields, distinct ordinal is ambiguous", base {astItems = astItems base ++
       [top (callerID {identOrdinal = Just 1}) (closure xID callerBody)]}),
   ("duplicate callee", base {astItems = astItems base ++ [top calleeID (closure qID calleeBody)]}),
   ("no caller", base {astItems = [top calleeID (closure qID calleeBody)]}),
   ("no callee", base {astItems = [top callerID (closure xID callerBody)]}),
   ("selection budget", base {astItems = replicate 65538 (AstString
       (AstBinder (global "string" Nothing) [AstRep "addr"] (Just False)) "") ++ astItems base}),
   ("empty group", base {astItems = AstBindGroup False [] : astItems base}),
   ("nonrec multi group", base {astItems = [AstBindGroup False
       [AstBind (AstBinder callerID [AstRep "lifted"] (Just False)) (closure xID callerBody),
        AstBind (AstBinder calleeID [AstRep "lifted"] (Just False)) (closure qID calleeBody)]]}),
   ("case binder collision", caseDoc sumScrut (intBinder xID) (PrimAlt (AstRep "int")) oneDefault),
   ("case binder wrong reps", caseDoc sumScrut (AstBinder sumID [AstRep "word"] Nothing)
       (PrimAlt (AstRep "int")) oneDefault),
   ("case binder no ordinal", caseDoc sumScrut (intBinder (sumID {identOrdinal = Nothing}))
       (PrimAlt (AstRep "int")) oneDefault),
   ("case alt type", caseDoc sumScrut (intBinder sumID) PolyAlt oneDefault),
   ("no alternatives", caseDoc sumScrut (intBinder sumID) (PrimAlt (AstRep "int")) []),
   ("extra alternative", caseDoc sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       (oneDefault ++ [AstAlt (LitAlt (NumberLiteral "int" "1")) [] tailExpr])),
   ("alternative binder", caseDoc sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       [AstAlt DefaultAlt [intBinder (local "extra" 0)] tailExpr]),
   ("tail uses original formal", bodyDoc (AstCase sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       [AstAlt DefaultAlt [] (AstApp calleeID [AstVar xID])])),
   ("tail ordinal capture", bodyDoc (AstCase sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       [AstAlt DefaultAlt [] (AstApp calleeID [AstVar (sumID {identOrdinal = Just 1})])])),
   ("PAP", bodyDoc (AstCase sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       [AstAlt DefaultAlt [] (AstApp calleeID [])])),
   ("oversaturated", bodyDoc (AstCase sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       [AstAlt DefaultAlt [] (AstApp calleeID [AstVar sumID, AstVar sumID])])),
   ("self call", bodyDoc (AstCase sumScrut (intBinder sumID) (PrimAlt (AstRep "int"))
       [AstAlt DefaultAlt [] (AstApp callerID [AstVar sumID])])),
   ("direct app bypass", bodyDoc tailExpr), ("extra tick", bodyDoc (AstTick "source" callerBody)),
   ("extra let", bodyDoc (AstLet False [] callerBody)),
   ("callee uses caller formal", calleeDoc (binary "quotInt#" (AstVar xID) (literal "3"))),
   ("callee app", calleeDoc (AstApp callerID [AstVar qID]))]
  ++ [("top binder envelope " ++ show (selected,label),
       mapBinding selected (\binder rhs -> (change binder,rhs)) base)
     | selected <- [callerID,calleeID], (label,change) <-
       [("missing exported", \b -> b {binderExported = Nothing}),
        ("wrong reps", \b -> b {binderReps = [AstRep "int"]})]]
  ++ [("formal full identity " ++ show (selected,label), changeRhs selected change base)
     | selected <- [callerID,calleeID], (label,mutate) <-
       [("missing ordinal", \i -> i {identOrdinal = Nothing}),
        ("qualified", \i -> i {identUnit = Just "main", identModule = Just "Main"}),
        ("parent", \i -> i {identParent = Just ""}),
        ("wrong namespace", \i -> i {identNamespace = "f"})],
       let change (AstClosure update ccs free [arg] expression reps deadEnd) =
             AstClosure update ccs free [arg {binderIdent = mutate (binderIdent arg)}] expression reps deadEnd
           change other = other]
  ++ [("caller original op/constant " ++ show (name,text),
       caseDoc (binary name (AstVar xID) (literal text)) (intBinder sumID)
         (PrimAlt (AstRep "int")) oneDefault)
     | (name,text) <- [("-#","2"),("*#","2"),("+#","3"),("+#","02"),("+#","+2"),("+#","٢")]]
  ++ [("callee original op/constant " ++ show (name,text),
       calleeDoc (binary name (AstVar qID) (literal text)))
     | (name,text) <- [("+#","3"),("quotWord#","3"),("quotInt#","0"),("quotInt#","03"),("quotInt#","-3")]]
  ++ [("full identity mutation " ++ label,
       mapBinding selected (\binder rhs -> (binder {binderIdent = change (binderIdent binder)}, rhs)) base)
     | selected <- [callerID,calleeID], (label,change) <-
       [("entity", \i -> i {identEntity = ConstructorEntity}),
        ("parent", \i -> i {identParent = Just ""}),
        ("namespace", \i -> i {identNamespace = "f"}),
        ("negative ordinal", \i -> i {identOrdinal = Just (-1)}),
        ("ordinal overflow", \i -> i {identOrdinal = Just 2147483648})]]
  ++ [("function envelope " ++ show (selected, label), changeRhs selected (const rhs) base)
     | selected <- [callerID,calleeID],
       let arg = if selected == callerID then xID else qID
           expression = if selected == callerID then callerBody else calleeBody,
       (label,rhs) <-
       [("CAF", AstClosure "updatable" "dont-care" [] [] expression (Just [AstRep "int"]) Nothing),
        ("captured", AstClosure "reentrant" "dont-care" [xID] [intBinder arg] expression (Just [AstRep "int"]) Nothing),
        ("two formals", AstClosure "reentrant" "dont-care" [] [intBinder arg,intBinder (local "other" 0)] expression (Just [AstRep "int"]) Nothing),
        ("wrong formal rep", AstClosure "reentrant" "dont-care" [] [AstBinder arg [AstRep "word"] Nothing] expression (Just [AstRep "int"]) Nothing),
        ("missing result", AstClosure "reentrant" "dont-care" [] [intBinder arg] expression Nothing Nothing),
        ("wrong result", AstClosure "reentrant" "dont-care" [] [intBinder arg] expression (Just [AstRep "word"]) Nothing),
        ("dead end", AstClosure "reentrant" "dont-care" [] [intBinder arg] expression (Just [AstRep "int"]) (Just True))]]

targetChecks :: [(String, Bool)]
targetChecks = [("target exact field refusal " ++ label,
    refused (projectIntTailCallPlan wanted method docHash sourceHash (const (Right changed)) base))
  | (label,changed) <-
    [("entity",target {tbEntity = "constructor"}), ("unit",target {tbUnit = "other"}),
     ("module",target {tbModule = "Other"}), ("name",target {tbName = "other"}),
     ("namespace",target {tbNs = "f"}), ("parent presence",target {tbParent = Just ""}),
     ("ordinal presence",target {tbOrd = Just 0}),
     ("owner",target {tbMethod = MethodRef "hs/other/Main" "b9"}),
     ("physical self target",target {tbMethod = MethodRef "hs/main/Main" "b7"}),
     ("leading zero label",target {tbMethod = MethodRef "hs/main/Main" "b09"}),
     ("label overflow",target {tbMethod = MethodRef "hs/main/Main" "b2147483648"}),
     ("class",target {tbClassEntry = "different.class"})]]
  ++ [("lookup failure is terminal", refused
      (projectIntTailCallPlan wanted method docHash sourceHash (const (Left "record lookup refused")) base))]
  ++ [("caller method refusal " ++ show changed, refused
      (projectIntTailCallPlan wanted changed docHash sourceHash lookupExact base))
     | changed <- [method {msBankX = 1}, method {msBankY = 0}, method {msName = "b00"},
         method {msName = "b2147483648"}, method {msName = "b-1"}, method {msOwner = ""}]]
  ++ [("bad hash " ++ show hashes, refused
      (projectIntTailCallPlan wanted method a b lookupExact base))
     | hashes@(a,b) <- [("",sourceHash),(docHash,"z" ++ drop 1 sourceHash)]]

planChecks :: [(String, Bool)]
planChecks = [("old gate refuses transfer " ++ gate, accepted base (\plan ->
    refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = gate}}))))
  | gate <- [planGate,planGateV11,planGateV12,planGateV13,planGateV14]]
  ++ [("layout cap/refusal " ++ label, accepted base (refused . validatePlan . change))
     | (label,change) <-
       [("slots exceed16", \p -> p {pSlots = pSlots p ++ [SlotDecl 16 2 TyLong]}),
        ("instructions exceed64", \p -> p {pCode = replicate 65 (OLabel "overflow" [0,1]) ++ pCode p}),
        ("RETURN instead of CONTINUE", \p -> p {pCode = take 19 (pCode p) ++ [OLdcInt 2,OIReturn]}),
        ("missing next", \p -> p {pCode = filter (/= OPutNext) (pCode p)}),
        ("uninitialized value", \p -> p {pCode = map (\op -> if op == OLLoad 4 then OLLoad 6 else op) (pCode p)})]]
  ++ [("physical arithmetic mutation is discriminated", accepted base (\plan ->
      let changed = plan {pCode = map (\op -> if op == OLdcLong 2 then OLdcLong 3 else op) (pCode plan)}
      in transfer changed maxBound (-991) /= transfer plan maxBound (-991)))]

-- Mutate only the encoded dedicated target operand. Object order may vary;
-- unknown, duplicate, missing or null keys must not become a valid target.
mapTargetWire :: (JVal -> JVal) -> JVal -> JVal
mapTargetWire change (JObj fields)
  | lookup "op" fields == Just (JStr "get_own_info") = JObj
      [(key, if key == "target" then change value else value) | (key,value) <- fields]
  | otherwise = JObj [(key,mapTargetWire change value) | (key,value) <- fields]
mapTargetWire change (JArr values) = JArr (map (mapTargetWire change) values)
mapTargetWire _ value = value
editObject :: ([(String,JVal)] -> [(String,JVal)]) -> JVal -> JVal
editObject change (JObj fields) = JObj (change fields)
editObject _ value = value
editIdentity :: ([(String,JVal)] -> [(String,JVal)]) -> JVal -> JVal
editIdentity change = editObject (map (\(key,value) ->
  (key,if key == "identity" then editObject change value else value)))
reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key,reverseObjects value) | (key,value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value
wireChecks :: [(String,Bool)]
wireChecks = [("target wire refusal " ++ label, accepted base (\plan ->
    case parseJson (encodePlan plan) of
      Right value -> refused (decodePlan (mapTargetWire change value))
      Left _ -> False))
  | (label,change) <-
    [("extra target key",editObject (("extra",JNull) :)),
     ("duplicate class",editObject (("class_entry",JStr "hs/main/Main.class") :)),
     ("missing method",editObject (filter ((/= "method") . fst))),
     ("null target",const JNull),
     ("extra identity key",editIdentity (("extra",JNull) :)),
     ("duplicate identity name",editIdentity (("name",JStr "divide3") :)),
     ("missing identity unit",editIdentity (filter ((/= "unit") . fst))),
     ("present empty parent",editIdentity (("parent",JStr "") :)),
     ("null parent",editIdentity (("parent",JNull) :)),
     ("ordinal leading zero",editIdentity (("ord",JNum "00") :)),
     ("negative ordinal",editIdentity (("ord",JNum "-1") :)),
     ("ordinal overflow",editIdentity (("ord",JNum "2147483648") :))]]
  ++ [("all object key order is immaterial", accepted base (\plan ->
      (parseJson (encodePlan plan) >>= decodePlan . reverseObjects) == Right plan))]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ [(label, refused (project doc)) | (label,doc) <- refusalDocs]
        ++ targetChecks ++ planChecks ++ wireChecks
  mapM_ (\(label,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ label)) checks
  let failures = [label | (label,False) <- checks]
  putStrLn (show (length checks - length failures) ++ "/" ++ show (length checks) ++ " IntTailCall checks passed")
  if null failures then pure () else exitFailure
