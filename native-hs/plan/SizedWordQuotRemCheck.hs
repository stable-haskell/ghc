-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-level projector and emitted-plan checks. GHC/JVM execution remains UNRUN.
module Main (main) where

import Data.Bits ((.&.))
import Data.List (isInfixOf)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import SizedWordQuotRem (projectSizedWordQuotRemPlan)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Row = Row String String Integer Op deriving (Eq, Show)
rowQ8, rowR16 :: Row
rowQ8 = Row "quotWord8#" "word8" 255 OLUDiv
rowR16 = Row "remWord16#" "word16" 65535 OLURem

rows :: [Row]
rows =
  [ rowQ8, Row "remWord8#" "word8" 255 OLURem
  , Row "quotWord16#" "word16" 65535 OLUDiv, rowR16
  , Row "quotWord32#" "word32" 4294967295 OLUDiv
  , Row "remWord32#" "word32" 4294967295 OLURem
  ]

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
hashA, hashB :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'

localA, localB :: AstIdent
localA = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
localB = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)

makeDoc :: String -> String -> String -> AstDoc
makeDoc op rep resultRep = makeDocArgs op rep rep rep resultRep [localA, localB]

makeDocArgs :: String -> String -> String -> String -> String -> [AstIdent] -> AstDoc
makeDocArgs op firstRep secondRep closureRep resultRep operands =
  makeDocWithIds op firstRep secondRep closureRep resultRep localA localB operands

makeDocWithIds :: String -> String -> String -> String -> String
               -> AstIdent -> AstIdent -> [AstIdent] -> AstDoc
makeDocWithIds op firstRep secondRep closureRep resultRep firstId secondId operands =
  let top = AstIdent BindingEntity (Just "main") (Just "Main") "v" op Nothing Nothing
      a = AstBinder firstId [AstRep firstRep] Nothing
      b = AstBinder secondId [AstRep secondRep] Nothing
      args = map AstVar operands
      body = AstOp (PrimOp op) args [AstRep resultRep] Nothing
      rhs = AstClosure "reentrant" "dont-care" [] [a,b] body (Just [AstRep closureRep]) Nothing
  in AstDoc "2.2-draft" "main" "Main" []
       [AstBindGroup False [AstBind (AstBinder top [AstRep "lifted"] (Just False)) rhs]] [] [] []

wanted :: String -> WantedWorker
wanted op = WantedWorker "main" "Main" op "v"
project :: String -> String -> String -> AstDoc -> Either String Plan
project op _ _ doc = projectSizedWordQuotRemPlan (wanted op) method hashA hashB doc

binders :: Plan -> Bool
binders p = pAdmission p == Admission (pWorker p) hashA hashB planGateV113
  && pMethod p == MethodRef "hs/main/Main" "b7"
  && pReserved p == exactReserved
  && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]

expectedCode :: Row -> Integer -> Integer -> [Op]
expectedCode (Row _ _ mask physical) dividendBank divisorBank =
  [ OLabel "entry" [0,1]
  , OALoad 1, OGetField, OLdcInt dividendBank, OLALoad, OLStore 2
  , OLLoad 2, OLdcLong mask, OLAnd, OLStore 2
  , OALoad 1, OGetField, OLdcInt divisorBank, OLALoad, OLStore 4
  , OLLoad 4, OLdcLong mask, OLAnd, OLStore 4
  , OLLoad 2, OLLoad 4, physical, OLdcLong mask, OLAnd, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn ]

data V = Fiber | Bank | Index Integer | Long Integer deriving (Eq, Show)

-- Execute the restricted emitted vocabulary over unbounded Integer values.
-- The result must match a separate modulo-width Integer oracle.
runPlan :: Plan -> Integer -> Integer -> Maybe Integer
runPlan plan first second = go (pCode plan) [] [] Nothing
  where
    go [OIReturn] [Index 2] _ result = result
    go (OLabel _ _ : code) stack locals result = go code stack locals result
    go (OALoad 1 : code) stack locals result = go code (Fiber:stack) locals result
    go (OGetField : code) (Fiber:stack) locals result = go code (Bank:stack) locals result
    go (OLdcInt i : code) stack locals result = go code (Index (toInteger i):stack) locals result
    go (OLALoad : code) (Index 0:Bank:stack) locals result = go code (Long first:stack) locals result
    go (OLALoad : code) (Index 1:Bank:stack) locals result = go code (Long second:stack) locals result
    go (OLdcLong n : code) stack locals result = go code (Long n:stack) locals result
    go (OLStore slot : code) (Long n:stack) locals result =
      go code stack ((slot,n):filter ((/=slot).fst) locals) result
    go (OLLoad slot : code) stack locals result = do
      n <- lookup slot locals
      go code (Long n:stack) locals result
    go (OLAnd : code) (Long y:Long x:stack) locals result = go code (Long (x .&. y):stack) locals result
    go (OLUDiv : code) (Long y:Long x:stack) locals result
      | y > 0 = go code (Long (x `div` y):stack) locals result
    go (OLURem : code) (Long y:Long x:stack) locals result
      | y > 0 = go code (Long (x `rem` y):stack) locals result
    go (OLAStore : code) (Long value:Index 0:Bank:stack) _ _ = go code stack [] (Just value)
    go _ _ _ _ = Nothing

oracle :: Row -> Integer -> Integer -> Maybe Integer
oracle (Row _ _ mask op) x y =
  let a = x .&. mask; b = y .&. mask
  in if b == 0 then Nothing else Just (if op == OLUDiv then a `div` b else a `rem` b)

cases :: [(Integer,Integer)]
cases =
  [ (0,1), (1,1), (7,3), (255,2), (65535,257), (4294967295,65535)
  , (18446744073709551615, 3), (9223372036854775808, 17)
  , (1311768467463790320, 4294967295), (4294967296, 256)
  ]

checkRow :: Row -> Bool
checkRow row@(Row op rep _ _) = case project op rep rep (makeDoc op rep rep) of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && binders plan
    && pCode plan == expectedCode row 0 1
    && all (\(x,y) -> runPlan plan x y == oracle row x y) cases

operandControls :: [(String,Bool)]
operandControls =
  [ ("reversed operands preserve declared bank order", case projectSizedWordQuotRemPlan
        (wanted "quotWord8#") method hashA hashB
        (makeDocArgs "quotWord8#" "word8" "word8" "word8" "word8" [localB,localA]) of
      Right plan -> pCode plan == expectedCode rowQ8 1 0
        && runPlan plan 3 255 == oracle rowQ8 255 3
      Left _ -> False)
  , ("repeated formal uses its one exact bank", case projectSizedWordQuotRemPlan
        (wanted "remWord16#") method hashA hashB
        (makeDocArgs "remWord16#" "word16" "word16" "word16" "word16" [localA,localA]) of
      Right plan -> pCode plan == expectedCode rowR16 0 0
        && runPlan plan 65535 9 == oracle rowR16 65535 65535
      Left _ -> False)
  , ("same spelling with different formal ordinal refuses", case projectSizedWordQuotRemPlan
        (wanted "quotWord8#") method hashA hashB
        (makeDocArgs "quotWord8#" "word8" "word8" "word8" "word8"
          [localA {identOrdinal = Just 1}, localB]) of
      Left _ -> True
      Right _ -> False)
  , ("aliased binary declarations refuse", case projectSizedWordQuotRemPlan
        (wanted "quotWord8#") method hashA hashB
        (makeDocWithIds "quotWord8#" "word8" "word8" "word8" "word8"
          localA localA [localA,localA]) of
      Left _ -> True
      Right _ -> False)
  ]

refusals :: [(String,Bool)]
refusals =
  [ ("zero divisor remains outside defined raw behavior",
       all (\row -> case row of Row op rep _ _ -> case project op rep rep (makeDoc op rep rep) of
          Right p -> runPlan p 17 0 == Nothing; Left _ -> False) rows)
  , ("wrong result representation refuses", case project "quotWord8#" "word8" "word16"
         (makeDoc "quotWord8#" "word8" "word16") of Left _ -> True; _ -> False)
  , ("wrong formal representation refuses", case projectSizedWordQuotRemPlan
         (wanted "quotWord8#") method hashA hashB
         (makeDocArgs "quotWord8#" "word16" "word8" "word8" "word8" [localA,localB])
       of Left _ -> True; _ -> False)
  , ("quotRem combined primop refuses", case project "quotRemWord8#" "word8" "word8"
         (makeDoc "quotRemWord8#" "word8" "word8") of Left _ -> True; _ -> False)
  , ("noncanonical method owner refuses", case projectSizedWordQuotRemPlan
         (wanted "quotWord8#") (MethodSpec "other/owner" "b7" 0 1) hashA hashB
         (makeDoc "quotWord8#" "word8" "word8") of Left why -> "owner" `isInfixOf` why; _ -> False)
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = [("six pinned sized primops project and execute", all checkRow rows)]
        ++ operandControls ++ refusals
      failed = [name | (name,ok) <- checks, not ok]
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if null failed then putStrLn "SizedWordQuotRemCheck: source controls passed" else exitFailure
