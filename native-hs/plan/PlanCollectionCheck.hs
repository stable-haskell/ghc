-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure collection/encoding controls. No capture, source eligibility, class
-- replay, publication, or native/JAR qualification is simulated here.
module Main (main) where

import Data.Char (ord)
import Data.List (isInfixOf)
import Jstg.Json (JVal (..), parseJson)
import PlanCollection
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

base :: String -> String -> Plan
base name label = Plan worker (MethodRef "hs/main/Main" label) doc src
  exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
  [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
   OLLoad 2, OLStore 4, OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore,
   OLdcInt 2, OIReturn] (Admission worker doc src planGate)
  where
    worker = WorkerIdent "main" "Main" name "v"
    doc = replicate 64 'a'
    src = replicate 64 'b'

first, second :: Plan
first = base "first" "b2"
second = base "second" "b10"

withWorker :: WorkerIdent -> Plan -> Plan
withWorker worker plan = plan {pWorker=worker,
  pAdmission=(pAdmission plan) {aWorker=worker}}

withGate :: String -> Plan -> Plan
withGate gate plan = plan {pAdmission=(pAdmission plan) {aGate=gate}}

refused :: Either String a -> Bool
refused (Left reason) = not (null reason)
refused (Right _) = False

accepted :: [Plan] -> (PlanPair -> Bool) -> Bool
accepted plans check = case makePlanPair plans of
  Right pair -> check pair
  Left _ -> False

encoded :: [Plan] -> String
encoded plans = case makePlanPair plans >>= encodePlanPair of
  Right text -> text
  Left why -> error ("invalid test pair: " ++ why)

membersExact :: PlanPair -> Bool
membersExact pair = case encodePlanPair pair >>= parseJson of
  Right (JObj [("method_plan_collection_schema",JNum "1"),("plans",JArr values)]) ->
    values == map (JStr . encodePlan) (pairPlans pair)
  _ -> False

-- Deliberately independent UTF-8 size reference for boundary assertions.
utf8Size :: String -> Int
utf8Size = sum . map width
  where
    width c | ord c < 128 = 1
            | ord c < 2048 = 2
            | ord c < 65536 = 3
            | otherwise = 4

tailPlan :: Plan
tailPlan = (withGate planGateV15 first) {pCode=take 13 (pCode first) ++
  [OALoad 1,OALoad 0,OGetOwnInfo target,OPutNext,OLdcInt 0,OIReturn]}
  where target = TargetBinding "binding" "main" "Main" "callee" "v" Nothing Nothing
          (MethodRef "hs/main/Main" "b99") "hs/main/Main.class"

checks :: [(String,Bool)]
checks =
  [("base plans valid",all ((== Right ()) . validatePlan) [first,second])
  ,("numeric b2 before b10",accepted [second,first] ((== [first,second]) . pairPlans))
  ,("reversed input same opaque value",makePlanPair [first,second] == makePlanPair [second,first])
  ,("member exact text and wrapper keys",accepted [first,second] membersExact)
  ,("arbitrary owner outside individual Java plan envelope",refused (makePlanPair [newOwner first,newOwner second]))
  ,("valid dotted module owner",accepted [dotted first,dotted second] membersExact)
  ,("same short name different full worker stays distinct",accepted
      [first,withWorker ((pWorker first) {wNs="default"}) second] membersExact)
  ,("canonical maximum label",accepted [first,second {pMethod=MethodRef "hs/main/Main" "b2147483647"}] membersExact)
  ,("canonical zero label",accepted [first {pMethod=MethodRef "hs/main/Main" "b0"},second] membersExact)
  ,("valid tail member outside pair profile",validatePlan tailPlan == Right ()
      && refused (makePlanPair [tailPlan,second]))]
  ++ [("member count " ++ show count,refused (makePlanPair (replicate count first)))
     | count <- [0,1,3,4 :: Int]]
  ++ [("return gate " ++ gate,accepted [withGate gate first,second] membersExact)
     | gate <- [planGate,planGateV11,planGateV12,planGateV13,planGateV14,planGateV16,planGateV17,planGateV18,planGateV19,planGateV110]]
  ++ [("canonical scalar string " ++ show name,accepted [base name "b2",second] membersExact)
     | name <- ["quote\" slash/ backslash\\", "\b\f\n\r\t\0\31", "\DEL", "λ", "😀"]]
  ++ [("surrogate refused " ++ show (ord value),refused (makePlanPair [base [value] "b2",second]))
     | value <- ['\xd800','\xdbff','\xdc00','\xdfff']]
  ++ [("malformed method " ++ label,refused (makePlanPair [first {pMethod=MethodRef "hs/main/Main" label},second]))
     | label <- ["b","b00","b01","b-1","b+1","b٢","b2147483648","b99999999999"]]
  ++ [("invalid pair " ++ label,refused (makePlanPair plans)) | (label,plans) <- invalidPairs]
  ++ [("escapes and raw Unicode",let text = encoded [base "λ😀/\"\\\n\0" "b2",second]
        in "λ😀/" `isInfixOf` text && not ("\\/" `isInfixOf` text)
          && not ("\\u03" `isInfixOf` text) && "\\\\u0000" `isInfixOf` text)
     ,("non-BMP counts four UTF-8 bytes",let text=encoded [base "😀" "b2",second]
        in utf8Size text == length text + 6)
     ,("exact total 1MiB accepted",accepted atLimit
        (\pair -> case encodePlanPair pair of Right text -> utf8Size text == 1048576; Left _ -> False))
     ,("one name byte beyond total cap refused",refused (makePlanPair beyondLimit))
     ,("escaped aggregate not individual byte bound",all ((<1048576) . utf8Size . encodePlan) escapedLarge
        && refused (makePlanPair escapedLarge))
     ,("Unicode bytes not String length",let plans=[base (replicate 140000 '😀') "b2",second]
        in length (encodePlan (base (replicate 140000 '😀') "b2")) < 1048576
          && refused (makePlanPair plans))]
  where
    newOwner plan = plan {pMethod=(pMethod plan) {mOwner="hs/actual/Recorded$Class"}}
    dotted plan = (withWorker ((pWorker plan) {wModule="Main.Nested"}) plan)
      {pMethod=(pMethod plan) {mOwner="hs/main/Main/Nested"}}

invalidPairs :: [(String,[Plan])]
invalidPairs =
  [("duplicate method",[first,second {pMethod=pMethod first}])
  ,("duplicate worker",[first,withWorker (pWorker first) second])
  ,("owner mismatch",[first,second {pMethod=MethodRef "hs/other/Main" "b10"}])
  ,("doc mismatch",[first,second {pDocHash=replicate 64 'c',
      pAdmission=(pAdmission second) {aDocHash=replicate 64 'c'}}])
  ,("source mismatch",[first,second {pSrcHash=replicate 64 'c',
      pAdmission=(pAdmission second) {aSrcHash=replicate 64 'c'}}])
  ,("admission mismatch",[first,second {pAdmission=(pAdmission second) {aWorker=pWorker first}}])
  ,("unknown gate",[withGate "native-plan-v99" first,second])
  ,("missing RETURN2",[first {pCode=take 14 (pCode first)},second])
  ,("wrong return constant",[first {pCode=take 13 (pCode first) ++ [OLdcInt 0,OIReturn]},second])
  ,("empty reserved",[first {pReserved=[]},second])
  ,("slot collision",[first {pSlots=SlotDecl 2 2 TyLong:pSlots first},second])
  ,("instruction budget",[first {pCode=replicate 65 (OLabel "entry" [0,1])},second])]

-- One added method-label digit adjusts parity independently of the duplicated
-- worker-name text. The boundary is based on full encoded bytes, not a guess.
boundarySeed :: [Plan]
boundarySeed = if even (length (encoded initial)) then initial
  else [base "x" "b2",second {pMethod=MethodRef "hs/main/Main" "b100"}]
  where initial = [base "x" "b2",second]

atLimit, beyondLimit, escapedLarge :: [Plan]
atLimit = case boundarySeed of
  [a,b] -> [base (replicate (1 + (1048576 - length (encoded boundarySeed)) `div` 2) 'x')
    (mName (pMethod a)),b]
  _ -> error "boundarySeed cardinality"
beyondLimit = case atLimit of
  [a,b] -> [withWorker ((pWorker a) {wName='x':wName (pWorker a)}) a,b]
  _ -> error "atLimit cardinality"
escapedLarge = [base (replicate 90000 '\\') "b2",base (replicate 90000 '\\' ++ "x") "b10"]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if all snd checks
    then putStrLn ("PlanCollectionCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
