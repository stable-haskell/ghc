-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Sized-Word bit family route controls, mirroring the FpConvert
-- route-check structure: per-lane SAME-JVal/typed-AST admission positives
-- through classifyWorkerDoc plus wrong-primop/rep mutants, legacy-outside,
-- bank, unit/module and stale-hash guards.
-- Covers the nine helper rows (andWord8#/orWord8#/xorWord8#,
-- andWord16#/orWord16#/xorWord16#, andWord32#/orWord32#/xorWord32# over
-- word8/word16/word32 reps): each pins the helper's exact v1.1 gate,
-- 22-op shape, long-bank slots, b7 method law, entry-label shape,
-- doc/source hashes and encode/decode roundtrip.
-- HONEST STATUS: shared PlanRoute registration is NOT yet wired -- the
-- parent wires projectSizedWordBitPlan into PlanRoute typedOutcomes at
-- intake (plus a route check-build Make target). Until then the 18
-- per-lane positives and the stale-hash pin stay RED (OutsideNativeIR);
-- the 9 refusal guards pass now and stay green after wiring.
-- All Haskell/native/JAR execution remains UNRUN until the assembled
-- build. Declared table: 18 positives + 2 bank + 3 mutants + 2 legacy +
-- 2 unit/module + 1 stale-hash = 28 controls.
module Main (main) where

import SizedWordBit (projectSizedWordBitPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted=WantedWorker "main" "Main" "rawSizedBit" "v"
method :: MethodSpec
method=MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash, staleDocHash, staleSourceHash :: String
docHash=replicate 64 'a'
sourceHash=replicate 64 'b'
staleDocHash=replicate 64 'c'
staleSourceHash=replicate 64 'd'
local :: String -> Integer -> JVal
local name ordinal=JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum (show ordinal))]
x, y :: JVal
x=local "x" 0
y=local "y" 1
binder :: JVal -> String -> JVal
binder i rep=JObj [("id",i),("reps",JArr [JStr rep])]
var :: JVal -> JVal
var i=JObj [("var",i)]
operation :: String -> String -> [JVal] -> JVal
operation name rep args=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr args),("result_reps",JArr [JStr rep])]
closure :: String -> String -> String -> [JVal] -> [JVal] -> JVal -> JVal
closure update ccs resultRep free args expression=JObj [("kind",JStr "closure"),("update",JStr update),("ccs",JStr ccs)
  ,("free",JArr free),("args",JArr args),("type_reps",JArr [JStr resultRep]),("body",expression)]
binaryBody :: String -> String -> JVal
binaryBody name rep=operation name rep [var x, var y]
validRhs :: String -> JVal -> JVal
validRhs rep body=closure "reentrant" "dont-care" rep [] [binder x rep, binder y rep] body
ident :: String -> String -> JVal
ident unit modul=JObj [("entity",JStr "binding"),("unit",JStr unit),("module",JStr modul)
  ,("name",JStr "rawSizedBit"),("ns",JStr "v")]
documentWith :: JVal -> JVal -> JVal
documentWith binderId rhs=JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft"),("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr []),("producer",JNull),("profile",JNull)
  ,("requires",JArr []),("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False),("binds",JArr
    [JObj [("binder",JObj [("id",binderId),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",rhs)]])]])]
document :: JVal -> JVal
document=documentWith (ident "main" "Main")
route :: MethodSpec -> JVal -> Either String LaneVerdict
route target raw=do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted target docHash sourceHash ast raw)
routeHash :: String -> String -> JVal -> Either String LaneVerdict
routeHash dh sh raw=do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted method dh sh ast raw)
unique :: (Plan -> Bool) -> Either String LaneVerdict -> Bool
unique test (Right (UniqueAdmitted p))=validatePlan p==Right () && test p
unique _ _=False
outside :: Either String LaneVerdict -> Bool
outside (Right OutsideNativeIR)=True
outside _=False
same :: LaneVerdict -> LaneVerdict -> Bool
same OutsideNativeIR OutsideNativeIR=True
same (UniqueAdmitted p) (UniqueAdmitted q)=p==q
same AmbiguousLanes AmbiguousLanes=True
same LaneLowerRefused LaneLowerRefused=True
same _ _=False
lanes :: [(String, String)]
lanes=[("andWord8#","word8"),("orWord8#","word8"),("xorWord8#","word8")
  ,("andWord16#","word16"),("orWord16#","word16"),("xorWord16#","word16")
  ,("andWord32#","word32"),("orWord32#","word32"),("xorWord32#","word32")]
laneChecks :: (String, String) -> [(String, Bool)]
laneChecks (lane, rep) =
  let raw = document (validRhs rep (binaryBody lane rep))
  in [(lane ++ " same reader document uniquely selects exact producer",case readAstDoc raw of
      Right ast -> unique (\p -> projectSizedWordBitPlan wanted method docHash sourceHash ast==Right p) (route method raw)
      Left _ -> False)
  ,(lane ++ " v1.1 fixed shape/bindings",unique (\p -> aGate (pAdmission p)==planGateV11 && length (pCode p)==22
      && pSlots p==[SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong] && pMethod p==MethodRef "hs/main/Main" "b7"
      && pDocHash p==docHash && pSrcHash p==sourceHash && [ids | OLabel _ ids <- pCode p]==[[0,1]]
      && (parseJson (encodePlan p) >>= decodePlan)==Right p) (route method raw))]
checks :: [(String,Bool)]
checks = concatMap laneChecks lanes
  ++ [("legacy sized-bit doc stays outside untyped router",case classifyWorker wanted method docHash sourceHash raw of OutsideNativeIR -> True; _ -> False)
    | let raw = document (validRhs "word8" (binaryBody "andWord8#" "word8"))]
  ++ (let raw = document (validRhs "word8" (binaryBody "andWord8#" "word8"))
      in [("bankX",outside (route (method {msBankX=1}) raw)),("bankY",outside (route (method {msBankY=0}) raw))])
  ++ [("refusal "++name,outside (route method (document rhs)))
    | (name, rhs) <-
      [("wrong primop",validRhs "word8" (binaryBody "and#" "word8"))
      ,("wrong rep",validRhs "word" (binaryBody "andWord8#" "word"))
      ,("swapped lane",validRhs "word16" (binaryBody "andWord8#" "word16"))]]
  ++ [("unknown primop agrees outside",case readAstDoc old of
      Right ast -> let previous=classifyWorker wanted method docHash sourceHash old
                  in outside (Right previous) && same previous (classifyWorkerDoc wanted method docHash sourceHash ast old)
      Left _ -> False)
    | let old=document (validRhs "word8" (binaryBody "bogus#" "word8"))]
  ++ [("guard "++name,outside (route method (documentWith (ident unit modul) rhs)))
    | (name, unit, modul) <- [("wrong unit","other","Main"),("wrong module","main","Other")]
    , let rhs = validRhs "word8" (binaryBody "andWord8#" "word8")]
  ++ [("stale hashes pin presented hashes",unique (\p -> pDocHash p==staleDocHash && pSrcHash p==staleSourceHash)
      (routeHash staleDocHash staleSourceHash (document (validRhs "word32" (binaryBody "xorWord32#" "word32")))))]
main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("SizedWordBit route: "++show (length checks)++" controls passed")
    else exitFailure
