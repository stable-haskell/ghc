-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Exact typed projector checks and an independent integer bit-scan oracle.
-- Actual Haskell/capture/native/JAR qualification remains UNRUN.
module Main (main) where

import Control.Monad (unless)
import Data.Bits ((.&.), shiftL, shiftR, testBit)
import Data.Either (isLeft)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import WordClz (projectWordClzPlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawClz" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: AstBinder
formal = AstBinder formalID [AstRep "word"] Nothing
body :: AstExpr
body = AstOp (PrimOp "clz#") [AstVar formalID] [AstRep "word"] Nothing
document :: AstDoc
document = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal] body (Just [AstRep "word"]) Nothing)]] [] [] []

project :: AstDoc -> Either String Plan
project = projectWordClzPlan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc inspect = case project doc of
  Right plan -> validatePlan plan == Right () && inspect plan
  Left _ -> False
roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

mapRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup rec binds) = AstBindGroup rec [AstBind b (change rhs) | AstBind b rhs <- binds]
    item other = other
mapFormal :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
mapFormal change = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureArgs = map change (closureArgs rhs)}
    transform other = other
setBody :: AstExpr -> AstDoc -> AstDoc
setBody expression = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureBody = expression}
    transform other = other

expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLdcInt 52, OLUShr, OLStore 6
  , OLLoad 6, OLdcLong 0, OLCmp, OIfeq "low"
  , OLdcLong 982, OLStore 4, OGoto "normalize"
  , OLabel "low" [0,1,2,6]
  , OLLoad 2, OLdcLong 4503599627370495, OLAnd, OLStore 6
  , OLdcLong 1034, OLStore 4
  , OLabel "normalize" [0,1,2,4,6]
  , OLLoad 6, OLdcLong 4607182418800017408, OLAdd, OLongBitsToDouble
  , OLdcLong (-4616189618054758400), OLongBitsToDouble, ODAdd
  , ODoubleToRawLongBits, OLdcInt 52, OLUShr, OLStore 6
  , OLLoad 4, OLLoad 6, OLSub, OLStore 4
  , OLLoad 4, OLdcLong 64, OLCmp, OIflt "done", OLdcLong 64, OLStore 4
  , OLabel "done" [0,1,2,4,6]
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
  ]

-- Count LONG stack words; this checks the static physical sequence shape.
peakWords :: [Op] -> Maybe Int
peakWords = walk 0 0
  where
    walk depth peak [] = if depth == 0 then Just peak else Nothing
    walk depth peak (op : rest) = do
      delta <- case op of
        OLabel _ _ -> Just 0; OALoad _ -> Just 1; OGetField -> Just 0
        OLdcInt _ -> Just 1; OLdcLong _ -> Just 2; OLALoad -> Just 0
        OLStore _ -> Just (-2); OLLoad _ -> Just 2
        OLAdd -> Just (-2); OLSub -> Just (-2); OLAnd -> Just (-2); OLCmp -> Just (-3)
        OLUShr -> Just (-1); OIfeq _ -> Just (-1); OIflt _ -> Just (-1)
        OGoto _ -> Just 0; OLongBitsToDouble -> Just 0
        ODoubleToRawLongBits -> Just 0; ODAdd -> Just (-2)
        OLAStore -> Just (-4); OIReturn -> Just (-1)
        _ -> Nothing
      let next = depth + delta
      if next < 0 then Nothing else walk next (max peak next) rest

reference :: Word64 -> Word64
reference x = fromIntegral (length (takeWhile not [testBit x n | n <- [63,62..0]]))

-- Independent software model of the frozen Double normalization formula.
normalized :: Word64 -> Word64
normalized x = if candidate < 64 then candidate else 64
  where
    high = shiftR x 52
    payload = if high /= 0 then high else x .&. 4503599627370495
    base = if high /= 0 then 982 else 1034
    magic = castWord64ToDouble (4607182418800017408 + payload)
    delta = castDoubleToWord64 (magic + castWord64ToDouble 13830554455654793216)
    exponentBits = (shiftR delta 52) .&. 2047
    candidate = base - exponentBits

powerEdges :: [Word64]
powerEdges =
  [ fromInteger value
  | n <- [0..63 :: Int], delta <- [-1,0,1 :: Integer]
  , let value = (1 `shiftL` n) + delta
  , value >= 0 && value <= toInteger (maxBound :: Word64) ]
  ++ [ (fromIntegral hi `shiftL` 52) + low
     | hi <- [0..4095 :: Int], low <- [0,1,4503599627370495] ]

-- Non-Op bodies that must refuse: case scrutiny, direct call, and both
-- let shapes, plus a captured free variable and a tick wrapper.
caseBody, callBody, letBody, letNoEscapeBody :: AstExpr
caseBody = AstCase body formal (PrimAlt (AstRep "word")) []
callBody = AstApp formalID [AstVar formalID]
letBody = AstLet False [AstBind formal (AstClosure "reentrant" "dont-care" [] [formal]
  body (Just [AstRep "word"]) Nothing)] body
letNoEscapeBody = AstLetNoEscape False [AstBind formal (AstClosure "reentrant" "dont-care" [] [formal]
  body (Just [AstRep "word"]) Nothing)] body

checks :: [(String, Bool)]
checks =
  [("exact 54-operation v1.4 plan, four labels, slots, and peak stack",
      accepted document (\p -> pCode p == expectedCode && length (pCode p) == 54
        && length [() | OLabel _ _ <- pCode p] == 4 && peakWords (pCode p) == Just 4
        && aGate (pAdmission p) == planGateV14
        && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        && pReserved p == exactReserved))
  ,("v1.4 full identity, method, hashes, and plan round trip",
      accepted document (\p -> pWorker p == WorkerIdent "main" "Main" "rawClz" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash
        && pSrcHash p == sourceHash && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV14
        && roundTrip p))
  ,("mandatory x=2 result is full Word count 62", normalized 2 == 62 && reference 2 == 62)
  ,("all high12 payloads and low16 values match independent integer bit scan",
      all (\hi -> normalized (fromIntegral hi `shiftL` 52)
          == reference (fromIntegral hi `shiftL` 52)) [0..4095 :: Int]
      && all (\lo -> normalized lo == reference lo) [0..65535])
  ,("one-hots, exponent boundaries, split edges, and full-width values match",
      all (\x -> normalized x == reference x)
        (powerEdges ++ [0,1,2,maxBound,0x8000000000000000,
          0x000fffffffffffff,0x0010000000000000,0xfff0000000000000,
          0x123456789abcdef0,0xdeadbeefcafef00d]))
  ,("other widths, wrong representations, identity, and closure mutants refuse",
      all (\name -> refused (setBody (AstOp (PrimOp name) [AstVar formalID]
        [AstRep "word"] Nothing) document))
        ["clz8#","clz16#","clz32#","clz64#","ctz#"]
      && refused (mapFormal (\a -> a {binderReps = [AstRep "word64"]}) document)
      && refused (setBody (AstOp (PrimOp "clz#") [AstVar formalID]
          [AstRep "word64"] Nothing) document)
      && refused (setBody (AstOp (PrimOp "clz#")
          [AstVar (formalID {identOrdinal = Just 1})] [AstRep "word"] Nothing) document)
      && refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureFree = [formalID]}
          other -> other) document)
      && refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureUpdate = "updatable"}
          other -> other) document)
      && refused (setBody (AstTick "tick" body) document))
  ,("case, call, and let bodies refuse",
      refused (setBody caseBody document)
      && refused (setBody callBody document)
      && refused (setBody letBody document)
      && refused (setBody letNoEscapeBody document))
  ,("wrong wanted identity, method, banks, owner, and hashes refuse",
      isLeft (projectWordClzPlan (wanted {wwName = "other"}) method docHash sourceHash document)
      && isLeft (projectWordClzPlan wanted method docHash sourceHash (document {astModule = "Other"}))
      && isLeft (projectWordClzPlan wanted method docHash sourceHash (document {astVersion = "2.1"}))
      && refusesWith (method {msName = "b07"}) document
      && refusesWith (method {msBankX = 1}) document && refusesWith (method {msBankY = 0}) document
      && refusesWith (method {msOwner = "elsewhere"}) document
      && isLeft (projectWordClzPlan wanted method "short" sourceHash document)
      && isLeft (projectWordClzPlan wanted method docHash "short" document))
  ]
  where
    refused = isLeft . project
    refusesWith m = isLeft . projectWordClzPlan wanted m docHash sourceHash

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  unless (null failed) $ do
    mapM_ (putStrLn . ("FAIL: " ++)) failed
    exitFailure
  putStrLn ("Word leading-zero checks passed: " ++ show (length checks))
