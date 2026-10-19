-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused projector checks; synthetic AST is admission evidence only.
-- Fresh pinned native/JAR edge execution remains UNRUN.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Word (Word32, Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import FpCompareCase (projectFpCompareCasePlan)

wantedF, wantedD :: WantedWorker
wantedF = WantedWorker "main" "Main" "rawFloatLtCase" "v"
wantedD = WantedWorker "main" "Main" "rawDoubleLtCase" "v"
methodF, methodD :: MethodSpec
methodF = MethodSpec "hs/main/Main" "b71" 0 1
methodD = MethodSpec "hs/main/Main" "b72" 0 1
-- Kept local so the production projector exports only its public entry point.
data FpLane = FpFloat | FpDouble deriving (Eq, Show)

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

leftID, rightID, caseID :: AstIdent
leftID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
rightID = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
caseID = AstIdent BindingEntity Nothing Nothing "v" "scrut" Nothing (Just 2)
local :: AstIdent -> [AstRep] -> AstBinder
local ident reps = AstBinder ident reps Nothing

topID :: String -> AstIdent
topID name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing

laneRep :: FpLane -> String
laneRep FpFloat = "float"
laneRep FpDouble = "double"

operation :: FpLane -> String
operation FpFloat = "ltFloat#"
operation FpDouble = "<##"

body :: FpLane -> AstExpr
body lane = AstCase
  (AstOp (PrimOp (operation lane)) [AstVar leftID, AstVar rightID] [AstRep "int"] Nothing)
  (local caseID [AstRep "int"]) (PrimAlt (AstRep "int"))
  [ AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "29"))
  , AstAlt (LitAlt (NumberLiteral "int" "1")) [] (AstLit (NumberLiteral "int" "17")) ]

document :: FpLane -> AstDoc
document lane = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder (topID workerName) [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [local leftID [AstRep rep], local rightID [AstRep rep]]
      (body lane) (Just [AstRep "int"]) Nothing)]] [] [] []
  where
    workerName = if lane == FpFloat then wwName wantedF else wwName wantedD
    rep = laneRep lane

projectF, projectD :: AstDoc -> Either String Plan
projectF = projectFpCompareCasePlan wantedF methodF docHash sourceHash
projectD = projectFpCompareCasePlan wantedD methodD docHash sourceHash

physicalCode :: FpLane -> [Op]
physicalCode lane =
  [OLabel "entry" [0,1]
  ,OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4]
  ++ (case lane of
        FpFloat -> [OLLoad 2,OL2I,OIntBitsToFloat,OLLoad 4,OL2I,OIntBitsToFloat,OFCmpG]
        FpDouble -> [OLLoad 2,OLongBitsToDouble,OLLoad 4,OLongBitsToDouble,ODCmpG])
  ++ [ OIflt "case_true"
     , OLdcLong 29, OLStore 6, OGoto "case_join"
     , OLabel "case_true" [0,1,2,4], OLdcLong 17, OLStore 6
     , OLabel "case_join" [0,1,2,4,6]
     , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn ]

accepted :: Either String Plan -> FpLane -> String -> Bool
accepted result lane name = case result of
  Right plan -> validatePlan plan == Right ()
    && pWorker plan == WorkerIdent "main" "Main" name "v"
    && pMethod plan == MethodRef "hs/main/Main" (if lane == FpFloat then "b71" else "b72")
    && pDocHash plan == docHash && pSrcHash plan == sourceHash
    && aGate (pAdmission plan) == planGateV16
    && pReserved plan == exactReserved
    && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    && pCode plan == physicalCode lane
    && length (pCode plan) == (if lane == FpFloat then 33 else 31)
    && roundTrip plan
  Left _ -> False
  where
    roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

setBody :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
setBody change doc = doc {astItems = map changeItem (astItems doc)}
  where
    changeItem (AstBindGroup rec binds) = AstBindGroup rec
      [AstBind binder (case rhs of
          closure@AstClosure {} -> closure {closureBody = change (closureBody closure)}
          other -> other) | AstBind binder rhs <- binds]
    changeItem item = item

refusals :: [(String, Bool)]
refusals =
  [ ("wrong lane operation", isLeft (projectF (setBody (const (body FpDouble)) (document FpFloat))))
  , ("mixed formal reps", isLeft (projectF ((document FpFloat)
      {astItems = case astItems (document FpFloat) of
        [AstBindGroup rec [AstBind b r@AstClosure {closureArgs = [x,y]}]] ->
          [AstBindGroup rec [AstBind b (r {closureArgs = [x,y {binderReps=[AstRep "double"]}]})]]
        items -> items}))
  , ("case is not direct operator", isLeft (projectF (setBody (const (AstTick "source" (body FpFloat))) (document FpFloat))))
  , ("wrong compare argument order", isLeft (projectF (setBody
      (\expr -> case expr of AstCase (AstOp op _ reps tycon) b t as -> AstCase (AstOp op [AstVar rightID,AstVar leftID] reps tycon) b t as; other -> other)
      (document FpFloat))))
  , ("wrong case alternative type", isLeft (projectD (setBody
      (\expr -> case expr of AstCase scrut b _ as -> AstCase scrut b (PrimAlt (AstRep "double")) as; other -> other)
      (document FpDouble))))
  , ("wrong comparison tag", isLeft (projectD (setBody
      (\expr -> case expr of AstCase scrut b t [def, AstAlt (LitAlt _) bs rhs] -> AstCase scrut b t [def, AstAlt (LitAlt (NumberLiteral "int" "0")) bs rhs]; other -> other)
      (document FpDouble))))
  , ("duplicate return arms refuse", isLeft (projectF (setBody
      (\expr -> case expr of
        AstCase scrut b t [def, AstAlt con binders _] ->
          AstCase scrut b t [def, AstAlt con binders (AstLit (NumberLiteral "int" "29"))]
        other -> other)
      (document FpFloat))))
  , ("changed worker identity refuses", isLeft (projectFpCompareCasePlan
      (wantedF {wwName="other"}) methodF docHash sourceHash (document FpFloat)))
  , ("method bank and hash mismatches refuse",
      isLeft (projectFpCompareCasePlan wantedF (methodF {msBankX=3}) docHash sourceHash (document FpFloat))
      && isLeft (projectF ((document FpFloat) {astVersion="2.1"})))
  ]

-- Independent high-level edge facts for the source fixtures. This is a
-- lightweight host check, not a substitute for the pinned native oracle.
floatWords :: [(Word32,Word32)]
floatWords =
  [(0x00000000,0x3f800000),(0x3f800000,0x00000000),(0x80000000,0x00000000)
  ,(0x00000000,0x80000000),(0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345)
  ,(0xff800000,0x7f800000),(0x00000001,0x00000000),(0xbf800000,0x00000000)]
doubleWords :: [(Word64,Word64)]
doubleWords =
  [(0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000)
  ,(0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000)
  ,(0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001)
  ,(0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000)
  ,(0xbff0000000000000,0x0000000000000000)]

edgeChecks :: [(String,Bool)]
edgeChecks =
  [ ("Float NaN and signed-zero edges are non-less", map floatResult floatWords == [17,29,29,29,29,29,17,29,17])
  , ("Double NaN and signed-zero edges are non-less", map doubleResult doubleWords == [17,29,29,29,29,29,17,29,17])
  ]
  where
    floatResult :: (Word32,Word32) -> Int
    floatResult (x,y) = if castWord32ToFloat x < castWord32ToFloat y then 17 else 29
    doubleResult :: (Word64,Word64) -> Int
    doubleResult (x,y) = if castWord64ToDouble x < castWord64ToDouble y then 17 else 29

checks :: [(String,Bool)]
checks =
  [ ("Float exact v1.6 plan", accepted (projectF (document FpFloat)) FpFloat (wwName wantedF))
  , ("Double exact v1.6 plan", accepted (projectD (document FpDouble)) FpDouble (wwName wantedD))
  , ("Float and Double cases reject unsupported shapes", all snd refusals)
  ] ++ edgeChecks

main :: IO ()
main = do
  let failed = [name | (name,ok) <- checks, not ok]
  unless (null failed) (mapM_ (hPutStrLn stderr) failed >> exitFailure)
  unless (length [() | (_,ok) <- checks, ok] == length checks)
    (hPutStrLn stderr "check accounting mismatch" >> exitFailure)
  putStrLn ("FP compare-case projector checks passed: " ++ show (length checks))
