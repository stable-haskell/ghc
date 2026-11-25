-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed projector, exact physical sequence, and independent integer oracle.
-- Synthetic AST/model checks are not capture or native/JAR evidence.
-- Actual compiler/capture/native/JAR qualification remains UNRUN.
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
import WordClz16 (projectWordClz16Plan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz16" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawClz16" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: AstBinder
formal = AstBinder formalID [AstRep "word"] Nothing
body :: AstExpr
body = AstOp (PrimOp "clz16#") [AstVar formalID] [AstRep "word"] Nothing
document :: AstDoc
document = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal] body (Just [AstRep "word"]) Nothing)]] [] [] []

project :: AstDoc -> Either String Plan
project = projectWordClz16Plan wanted method docHash sourceHash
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
  [ OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad
  , OLdcLong 65535, OLAnd, OLStore 2
  , OLLoad 2, OLdcLong 1065353216, OLAdd, OLStore 2
  , OLLoad 2, OL2I, OIntBitsToFloat, OLdcInt (-1082130432), OIntBitsToFloat
  , OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 4
  , OLdcLong 119, OLLoad 4, OLdcInt 23, OLUShr, OLSub, OLStore 2
  , OLLoad 2, OLdcInt 4, OLUShr, OLStore 4
  , OLLoad 2, OLLoad 4, OLSub, OLdcLong 31, OLAnd, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
  ]

peakWords :: [Op] -> Maybe Int
peakWords = walk 0 0
  where
    walk depth peak [] = if depth == 0 then Just peak else Nothing
    walk depth peak (op : rest) = do
      delta <- case op of
        OLabel _ _ -> Just 0
        OALoad _ -> Just 1
        OGetField -> Just 0
        OLdcInt _ -> Just 1
        OLdcLong _ -> Just 2
        OLALoad -> Just 0
        OLStore _ -> Just (-2)
        OLLoad _ -> Just 2
        OLAdd -> Just (-2)
        OLSub -> Just (-2)
        OLAnd -> Just (-2)
        OLUShr -> Just (-1)
        OL2I -> Just (-1)
        OIntBitsToFloat -> Just 0
        OFAdd -> Just (-1)
        OFloatToRawIntBits -> Just 0
        OI2L -> Just 1
        OLAStore -> Just (-4)
        OIReturn -> Just (-1)
        _ -> Nothing
      let next = depth + delta
      if next < 0 then Nothing else walk next (max peak next) rest

reference :: Word64 -> Word64
reference x = fromIntegral (length (takeWhile not [testBit low n | n <- [15,14..0]]))
  where low = x .&. 65535

-- Pure model of the admitted Float normalization, checked against the bit scan.
normalized :: Word64 -> Word64
normalized x = fromIntegral ((b - shiftR b 4) .&. 31)
  where
    u = x .&. 65535
    magic :: Word32
    magic = fromIntegral (0x3f800000 + u)
    delta = castFloatToWord32 (castWord32ToFloat magic + (-1.0))
    exponentBits = (shiftR delta 23) .&. 255
    b :: Word64
    b = 119 - fromIntegral exponentBits

checks :: [(String, Bool)]
checks =
  [("exact 46-operation plan, slots, and reserved inputs",
      accepted document (\p -> pCode p == expectedCode && length (pCode p) == 46
        && peakWords (pCode p) == Just 5
        && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved p == exactReserved))
  ,("v1.4 admission, worker, method, and hashes",
      accepted document (\p -> pWorker p == WorkerIdent "main" "Main" "rawClz16" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7"
        && pDocHash p == docHash && pSrcHash p == sourceHash
        && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV14
        && roundTrip p))
  ,("input 2 returns mandatory count 14", normalized 2 == 14 && reference 2 == 14)
  ,("zero, high-only, sign, and onehot samples match bit scan",
      all (\x -> normalized x == reference x)
        ([0,1,2,14,0x7fff,0x8000,0xffff,0x10000,0x8000000000000000,
          0xffff0000,0xdeadbeef12345678]
         ++ [shiftL 1 n | n <- [0..63 :: Int]]))
  ,("all low16 inputs agree and produce full counts",
      all (\u -> normalized u == reference u && normalized u <= 16) [0..65535])
  ,("selected high masks preserve all low16 counts",
      all (\x -> normalized x == reference x)
        [high .|. low
        | high <- [0x10000, 0x8000000000000000, 0xffff000000000000, 0xdeadbeef12340000]
        , low <- [0..65535]])
  ,("clz8# and other primitive families refuse",
      refused (setBody (AstOp (PrimOp "clz8#") [AstVar formalID] [AstRep "word"] Nothing) document)
      && refused (setBody (AstOp (PrimOp "not#") [AstVar formalID] [AstRep "word"] Nothing) document))
  ,("wrong input/result reps and complete operand identity refuse",
      refused (mapFormal (\a -> a {binderReps = [AstRep "word64"]}) document)
      && refused (setBody (AstOp (PrimOp "clz16#") [AstVar formalID] [AstRep "word64"] Nothing) document)
      && refused (setBody (AstOp (PrimOp "clz16#")
          [AstVar (formalID {identOrdinal = Just 1})] [AstRep "word"] Nothing) document))
  ,("capture, update, arity, and operation wrappers refuse",
      refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureFree = [formalID]}
          AstConRhs {} -> error "fixture expected closure") document)
      && refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureUpdate = "updatable"}
          AstConRhs {} -> error "fixture expected closure") document)
      && refused (setBody (AstOp (PrimOp "clz16#") [] [AstRep "word"] Nothing) document)
      && refused (setBody (AstTick "tick" body) document))
  ,("profiling, extra argument, and bad document identity refuse",
      refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureCcs = "caf"}
          AstConRhs {} -> error "fixture expected closure") document)
      && refused (mapRhs (\r -> case r of
          c@AstClosure {} -> c {closureArgs = [formal, formal]}
          AstConRhs {} -> error "fixture expected closure") document)
      && isLeft (projectWordClz16Plan (wanted {wwName = "other"}) method docHash sourceHash document)
      && isLeft (projectWordClz16Plan wanted method docHash sourceHash (document {astModule = "Other"}))
      && isLeft (projectWordClz16Plan wanted method docHash sourceHash (document {astVersion = "2.1"})))
  ,("ambiguity, method, banks, owner, and hashes refuse",
      refused (document {astItems = astItems document ++ astItems document})
      && refusesWith (method {msName = "b07"}) document
      && refusesWith (method {msBankX = 1}) document
      && refusesWith (method {msBankY = 0}) document
      && refusesWith (method {msOwner = "elsewhere"}) document
      && isLeft (projectWordClz16Plan wanted method "short" sourceHash document)
      && isLeft (projectWordClz16Plan wanted method docHash "short" document))
  ]
  where
    refused = isLeft . project
    refusesWith m = isLeft . projectWordClz16Plan wanted m docHash sourceHash

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  unless (null failed) $ do
    mapM_ (putStrLn . ("FAIL: " ++)) failed
    exitFailure
  putStrLn ("Word16 leading-zero checks passed: " ++ show (length checks))
