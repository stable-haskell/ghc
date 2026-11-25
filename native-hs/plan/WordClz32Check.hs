-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed projector, exact physical sequence, and independent integer oracle.
-- Synthetic AST/model checks are not capture or native/JAR evidence.
-- Actual Haskell/capture/native/JAR qualification remains UNRUN.
module Main (main) where

import Control.Monad (unless)
import Data.Bits ((.&.), (.|.), shiftL, shiftR, testBit)
import Data.Either (isLeft)
import Data.Word (Word32, Word64)
import GHC.Float (castFloatToWord32, castWord32ToFloat)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import WordClz32 (projectWordClz32Plan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz32" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawClz32" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: AstBinder
formal = AstBinder formalID [AstRep "word"] Nothing
body :: AstExpr
body = AstOp (PrimOp "clz32#") [AstVar formalID] [AstRep "word"] Nothing
document :: AstDoc
document = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal] body (Just [AstRep "word"]) Nothing)]] [] [] []

project :: AstDoc -> Either String Plan
project = projectWordClz32Plan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc inspect = case project doc of
  Right plan -> validatePlan plan == Right () && inspect plan
  Left _ -> False
roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan
omittedDoneSlotRefused :: Bool
omittedDoneSlotRefused = case project document of
  Right plan -> isLeft (validatePlan (plan {pCode = map omitSlotSix (pCode plan)}))
  Left _ -> False
  where
    omitSlotSix (OLabel "done" _) = OLabel "done" [0,1,2,4]
    omitSlotSix op = op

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
  [ OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad
  , OLdcLong 4294967295, OLAnd, OLStore 2
  , OLLoad 2, OLdcInt 16, OLUShr, OLdcLong 0, OLCmp, OIfeq "low"
  , OLLoad 2, OLdcInt 16, OLUShr, OLStore 2, OLdcLong 119, OLStore 6, OGoto "normalize"
  , OLabel "low" [0,1,2]
  , OLLoad 2, OLdcLong 65535, OLAnd, OLStore 2, OLdcLong 135, OLStore 6
  , OLabel "normalize" [0,1,2,6]
  , OLLoad 2, OLdcLong 1065353216, OLAdd, OLStore 2
  , OLLoad 2, OL2I, OIntBitsToFloat, OLdcInt (-1082130432)
  , OIntBitsToFloat, OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295
  , OLAnd, OLStore 4, OLLoad 6, OLLoad 4, OLdcInt 23, OLUShr, OLSub
  , OLStore 4, OLLoad 4, OLdcLong 32, OLCmp, OIflt "done", OLdcLong 32, OLStore 4
  , OLabel "done" [0,1,2,4,6]
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
  ]

-- Branches enter and leave with an empty computational stack, so a linear
-- instruction walk counts the exact maximum across all basic blocks.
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
        OLUShr -> Just (-1); OL2I -> Just (-1); OIfeq _ -> Just (-1)
        OIflt _ -> Just (-1)
        OGoto _ -> Just 0; OIntBitsToFloat -> Just 0; OFAdd -> Just (-1)
        OFloatToRawIntBits -> Just 0; OI2L -> Just 1; OLAStore -> Just (-4)
        OIReturn -> Just (-1); _ -> Nothing
      let next = depth + delta
      if next < 0 then Nothing else walk next (max peak next) rest

reference :: Word64 -> Word64
reference x = fromIntegral (length (takeWhile not [testBit low n | n <- [31,30..0]]))
  where low = x .&. 0xffffffff

-- Independent IEEE Float/bitcast model of the encoded exponent.
floatExponent :: Word64 -> Word64
floatExponent u = fromIntegral exponentBits
  where
    magic :: Word32
    magic = fromIntegral (0x3f800000 + u)
    delta = castFloatToWord32 (castWord32ToFloat magic + (-1.0))
    exponentBits = (shiftR delta 23) .&. 255

normalized :: Word64 -> Word64
normalized x = if candidate < 32 then candidate else 32
  where
    word = x .&. 0xffffffff
    high = shiftR word 16
    low = word .&. 65535
    selected = if high /= 0 then high else low
    base = if high /= 0 then 119 else 135
    candidate = base - floatExponent selected

checks :: [(String, Bool)]
checks =
  [("exact 64-operation plan, four labels, slots, and reserved inputs",
      accepted document (\p -> pCode p == expectedCode && length (pCode p) == 64
        && length [() | OLabel _ _ <- pCode p] == 4 && peakWords (pCode p) == Just 5
        && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        && pReserved p == exactReserved))
  ,("validator rejects done label that omits initialized slot 6",
      omittedDoneSlotRefused)
  ,("v1.4 admission, worker, method, and hashes",
      accepted document (\p -> pWorker p == WorkerIdent "main" "Main" "rawClz32" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash
        && pSrcHash p == sourceHash && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV14
        && roundTrip p))
  ,("input 2 returns mandatory count 30", normalized 2 == 30 && reference 2 == 30)
  ,("all low16 and all nonzero high16 values match integer bit scan",
      all (\u -> normalized u == reference u) [0..65535]
      && all (\hi -> all (\lo -> normalized ((hi `shiftL` 16) .|. lo)
          == reference ((hi `shiftL` 16) .|. lo)) [0,1,0x8000,0xffff]) [1..65535])
  ,("high Word bits are ignored and edges match low32 bit scan",
      all (\x -> normalized x == reference x)
        ([0,1,2,0xffffffff,0x100000000,0x100000001,0xffffffff00000000,
          0x8000000000000000,0xdeadbeef12345678,0xffff000000000000,
          0x55555555aaaaaaaa,0xaaaaaaaa55555555]
         ++ [shiftL 1 n | n <- [0..63 :: Int]]
         ++ [fromIntegral (p + d) | p <- [1,2,15,16,31,32,63 :: Int], d <- [-1,0,1]]))
  ,("other primops refuse, including adjacent clz widths",
      all (\name -> refused (setBody (AstOp (PrimOp name) [AstVar formalID]
        [AstRep "word"] Nothing) document)
        ["clz8#","clz16#","clz64#","clz#","clz","ctz32#","not#"]))
  ,("wrong reps, complete operand identity, and closure shape refuse",
      refused (mapFormal (\a -> a {binderReps = [AstRep "word64"]}) document)
      && refused (setBody (AstOp (PrimOp "clz32#") [AstVar formalID] [AstRep "word64"] Nothing) document)
      && refused (setBody (AstOp (PrimOp "clz32#")
          [AstVar (formalID {identOrdinal = Just 1})] [AstRep "word"] Nothing) document)
      && refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureFree = [formalID]}
          AstConRhs {} -> error "fixture expected closure") document)
      && refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureUpdate = "updatable"}
          AstConRhs {} -> error "fixture expected closure") document)
      && refused (setBody (AstTick "tick" body) document))
  ,("wanted identity, ambiguity, method, banks, owner, and hashes refuse",
      refused (document {astItems = astItems document ++ astItems document})
      && isLeft (projectWordClz32Plan (wanted {wwName = "other"}) method docHash sourceHash document)
      && isLeft (projectWordClz32Plan wanted method docHash sourceHash (document {astModule = "Other"}))
      && isLeft (projectWordClz32Plan wanted method docHash sourceHash (document {astVersion = "2.1"}))
      && refusesWith (method {msName = "b07"}) document
      && refusesWith (method {msBankX = 1}) document && refusesWith (method {msBankY = 0}) document
      && refusesWith (method {msOwner = "elsewhere"}) document
      && isLeft (projectWordClz32Plan wanted method "short" sourceHash document)
      && isLeft (projectWordClz32Plan wanted method docHash "short" document))
  ]
  where
    refused = isLeft . project
    refusesWith m = isLeft . projectWordClz32Plan wanted m docHash sourceHash

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  unless (null failed) $ do
    mapM_ (putStrLn . ("FAIL: " ++)) failed
    exitFailure
  putStrLn ("Word32 leading-zero checks passed: " ++ show (length checks))
