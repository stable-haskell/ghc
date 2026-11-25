-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic routing checks, not schema validation or captured source proof.
-- Production supplies the SAME fully validated original document to the raw
-- and typed inputs. Deliberately conflicting pairs only test fail-closed
-- ambiguity. Compiler/checker/capture/native/JAR execution remains UNRUN.
-- Narrow result upper bits are undefined in GHC; no native equality is
-- claimed here. Original narrow programs observe only declared low bits.
module Main (main) where

import Data.Either (isLeft)
import WordBitReverse (projectWordBitReversePlan)
import WordBitReverseWide (projectWordBitReverseWidePlan)
import WordBitReverseNative (projectWordBitReverseNativePlan)
import Jstg.Ast (AstDoc (..), readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "worker" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

rows :: [(String, String, Int)]
rows = [("bitReverse8#", "word", 47), ("bitReverse16#", "word", 59)]

-- Opaque headers allow typed decoding only; they do not assert full admission.
document :: String -> String -> String -> JVal
document name input output = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  ,("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  ,("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  ,("producer", JNull), ("profile", JNull), ("requires", JArr [])
  ,("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  ,("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False)
    ,("binds", JArr [JObj
      [("binder", JObj [("id", global), ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
      ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant")
        ,("ccs", JStr "dont-care"), ("free", JArr [])
        ,("args", JArr [JObj [("id", local), ("reps", JArr [JStr input])]])
        ,("type_reps", JArr [JStr output])
        ,("body", JObj [("e", JStr "op")
          ,("op", JObj [("k", JStr "primop"), ("name", JStr name)])
          ,("args", JArr [JObj [("var", local)]])
          ,("result_reps", JArr [JStr output])])])]])]])]
  where
    global = JObj [("entity", JStr "binding"), ("unit", JStr "main")
      ,("module", JStr "Main"), ("name", JStr "worker"), ("ns", JStr "v")]
    local = JObj [("entity", JStr "binding"), ("name", JStr "x"), ("ns", JStr "v"), ("ord", JNum "0")]

route :: MethodSpec -> JVal -> Either String LaneVerdict
route target raw = do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted target docHash sourceHash ast raw)
outside :: Either String LaneVerdict -> Bool
outside (Right OutsideNativeIR) = True
outside _ = False

checks :: [(String, Bool)]
checks = concat
  [[(name ++ " unique exact v1.2 source plan", case readAstDoc raw of
       Right ast -> case route method raw of
         Right (UniqueAdmitted plan) -> validatePlan plan == Right ()
           && projectWordBitReversePlan wanted method docHash sourceHash ast == Right plan
           && aGate (pAdmission plan) == planGateV12
           && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
           && length (pCode plan) == size
         _ -> False
       Left _ -> False)
    ,(name ++ " raw-only legacy stays outside", case classifyWorker wanted method docHash sourceHash raw of
       OutsideNativeIR -> True; _ -> False)
    ,(name ++ " wrong result representation refuses", outside
       (route method (document name rep "word32")))
    ,(name ++ " wrong bank refuses", outside (route (method {msBankX = 5}) raw))
    ,(name ++ " empty typed document cannot reinterpret raw source", case readAstDoc raw of
       Right ast -> outside (Right (classifyWorkerDoc wanted method docHash sourceHash (ast {astItems = []}) raw))
       Left _ -> False)]
  | (name, rep, size) <- rows, let raw = document name rep rep]
  ++ [("unchanged legacy " ++ name, case (readAstDoc raw, classifyWorker wanted method docHash sourceHash raw) of
        (Right ast, UniqueAdmitted old) -> case classifyWorkerDoc wanted method docHash sourceHash ast raw of
          UniqueAdmitted current -> old == current
          _ -> False
        _ -> False)
      | (name, rep) <- [("negateInt#", "int"), ("not#", "word")]
      , let raw = document name rep rep]
  ++ [(name ++ " conflicting typed/raw inputs are ambiguous", case readAstDoc raw of
        Right ast -> case (classifyWorker wanted method docHash sourceHash legacy,
                           classifyWorkerDoc wanted method docHash sourceHash ast legacy) of
          (UniqueAdmitted _, AmbiguousLanes) -> True
          _ -> False
        Left _ -> False)
      | (name, rep, _) <- rows, let raw = document name rep rep]
  -- Sibling widths left this narrow slice when their own lanes landed:
  -- the narrow projector still refuses each sibling, while the global
  -- route unique-admits it through its proper sibling projector at the
  -- frozen v1.12 18-op (32-bit) / 16-op (64-bit and generic) shape.
  ++ concat
  [[(prim ++ " narrow projector refuses sibling", case readAstDoc raw of
       Right ast -> isLeft (projectWordBitReversePlan wanted method docHash sourceHash ast)
       Left _ -> False)
    ,(prim ++ " global route unique-admits proper sibling projector", case readAstDoc raw of
       Right ast -> case route method raw of
         Right (UniqueAdmitted plan) -> validatePlan plan == Right ()
           && projector wanted method docHash sourceHash ast == Right plan
           && aGate (pAdmission plan) == planGateV112
           && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
           && length (pCode plan) == size
         _ -> False
       Left _ -> False)]
    | (prim, rep, projector, size) <-
      [("bitReverse32#", "word", projectWordBitReverseWidePlan, 18)
      ,("bitReverse64#", "word64", projectWordBitReverseWidePlan, 16)
      ,("bitReverse#", "word", projectWordBitReverseNativePlan, 16)]
    , let raw = document prim rep rep]
  where legacy = document "negateInt#" "int" "int"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("narrow Word bit-reversal route: " ++ show (length checks) ++ " controls passed")
    else exitFailure
