-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- Source checks only; GHC/native/JVM execution and validation remain UNRUN.
module Main (main) where

import Data.Either (isLeft)
import Data.Word (Word64)
import Word64QuotRem (projectWord64QuotRemPlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

hashDoc, hashSource :: String
hashDoc = replicate 64 'a'
hashSource = replicate 64 'b'

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawDivide" "v"

top, x, y :: AstIdent
top = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawDivide" Nothing Nothing
x = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
y = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)

document :: String -> [AstIdent] -> AstDoc
document primitive operands = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder top [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" []
      [AstBinder x [AstRep "word64"] Nothing, AstBinder y [AstRep "word64"] Nothing]
      (AstOp (PrimOp primitive) (map AstVar operands) [AstRep "word64"] Nothing)
      (Just [AstRep "word64"]) Nothing)]] [] [] []

project :: AstDoc -> Either String Plan
project = projectWord64QuotRemPlan wanted method hashDoc hashSource

alterRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
alterRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) =
      AstBindGroup recursive [AstBind binder (change rhs) | AstBind binder rhs <- binds]
    item other = other

alterTop :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
alterTop change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) =
      AstBindGroup recursive [AstBind (change binder) rhs | AstBind binder rhs <- binds]
    item other = other

accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Right decoded -> decoded == plan && validatePlan decoded == Right ()
  Left _ -> False

modulus, maximumWord :: Integer
modulus = 2 ^ (64 :: Int)
maximumWord = modulus - 1

data Value = Fiber | Bank | Index Integer | WordValue Word64
  deriving (Eq, Show)

-- Interpret the ACTUAL emitted instructions, including bank order, stores,
-- 64-bit values and unsigned division. The Integer oracle below does not
-- interpret instructions, locals or the result bank.
physical :: Plan -> Integer -> Integer -> Maybe (Integer, Int)
physical plan first second = go (pCode plan) [] [] Nothing 0
  where
    width (WordValue _) = 2
    width _ = 1
    peak stack = sum (map width stack)
    next rest stack locals output high = go rest stack locals output (max high (peak stack))
    go [OIReturn] [Index 2] _ (Just result) high = Just (toInteger result, high)
    go (OLabel _ _ : rest) [] locals output high = next rest [] locals output high
    go (OALoad 1 : rest) stack locals output high = next rest (Fiber : stack) locals output high
    go (OGetField : rest) (Fiber : stack) locals output high = next rest (Bank : stack) locals output high
    go (OLdcInt n : rest) stack locals output high = next rest (Index n : stack) locals output high
    go (OLALoad : rest) (Index bank : Bank : stack) locals output high
      | bank == 0 || bank == 1 =
          next rest (WordValue (fromInteger (if bank == 0 then first else second)) : stack) locals output high
    go (OLStore slot : rest) (WordValue value : stack) locals output high =
      next rest stack ((slot, value) : filter ((/= slot) . fst) locals) output high
    go (OLLoad slot : rest) stack locals output high = do
      value <- lookup slot locals
      next rest (WordValue value : stack) locals output high
    go (operation : rest) (WordValue right : WordValue left : stack) locals output high
      | operation == OLUDiv && right /= 0 =
          next rest (WordValue (left `quot` right) : stack) locals output high
      | operation == OLURem && right /= 0 =
          next rest (WordValue (left `rem` right) : stack) locals output high
    go (OLAStore : rest) (WordValue value : Index 0 : Bank : stack) locals _ high =
      next rest stack locals (Just value) high
    go _ _ _ _ _ = Nothing

-- Independent unbounded unsigned Integer arithmetic. All inputs below are
-- in 0..2^64-1; zero divisors are excluded. This is not native/JVM evidence.
reference :: String -> Integer -> Integer -> Integer
reference primitive dividend divisor =
  if primitive == "quotWord64#" then dividend `quot` divisor else dividend `rem` divisor

pool :: [Integer]
pool = [0, 1, 2, 3, 7, 17, 100, 101, 2 ^ (31 :: Int) - 1,
        2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (63 :: Int) - 1,
        2 ^ (63 :: Int), 2 ^ (63 :: Int) + 1,
        0x0123456789abcdef, 0xfedcba9876543210, maximumWord - 1, maximumWord]

-- Four actual AST operand shapes: forward, reversed and both repeated banks.
shapes :: [(String, [AstIdent], Integer -> Integer -> (Integer, Integer))]
shapes = [("xy", [x,y], (,)), ("yx", [y,x], flip (,)),
          ("xx", [x,x], \a _ -> (a,a)), ("yy", [y,y], \_ b -> (b,b))]

-- Replace a complete formal identity consistently, never just its ordinal.
reidentify :: AstIdent -> AstIdent -> AstDoc -> AstDoc
reidentify old new = alterRhs $ \case
  closure@AstClosure {} -> closure
    { closureArgs = [if binderIdent binder == old then binder {binderIdent = new}
        else binder | binder <- closureArgs closure]
    , closureBody = case closureBody closure of
        AstOp operation arguments reps result -> AstOp operation
          (map replaceArgument arguments) reps result
        expression -> expression
    }
  other -> other
  where
    replaceArgument (AstVar ident) | ident == old = AstVar new
    replaceArgument argument = argument

geometryChecks :: [(String, Bool)]
geometryChecks =
  [("maximum local ordinal remains admissible", accepted
      (reidentify x (x {identOrdinal = Just 2147483647}) (document "quotWord64#" [x,y])) roundTrip)]
  ++ [(primitive ++ " geometry " ++ shape, accepted (document primitive operands) $ \plan ->
      length (pCode plan) == 22 && aGate (pAdmission plan) == planGateV113
      && pCode plan == expectedCode operation operands
      && pSlots plan == [SlotDecl slot 2 TyLong | slot <- [2,4,6]]
      && pWorker plan == WorkerIdent "main" "Main" "rawDivide" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7"
      && pDocHash plan == hashDoc && pSrcHash plan == hashSource
      && length [() | OLabel _ _ <- pCode plan] == 1
      && length [() | op <- pCode plan, op == operation] == 1
      && roundTrip plan)
  | (primitive, operation) <- [("quotWord64#", OLUDiv), ("remWord64#", OLURem)]
  , (shape, operands, _) <- shapes]

expectedCode :: Op -> [AstIdent] -> [Op]
expectedCode operation [dividend, divisor] =
  [OLabel "entry" [0,1]] ++ readBank dividend 2 ++ readBank divisor 4
  ++ [OLLoad 2, OLLoad 4, operation, OLStore 6]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
  where
    readBank ident slot =
      [OALoad 1, OGetField, OLdcInt (if ident == x then 0 else 1), OLALoad, OLStore slot]
expectedCode _ _ = []

modelChecks :: [(String, Bool)]
modelChecks =
  [(primitive ++ " " ++ shape ++ " " ++ show (a,b),
      accepted (document primitive operands) $ \plan ->
        physical plan a b == Just (reference primitive dividend divisor, 4))
  | primitive <- ["quotWord64#", "remWord64#"], (shape, operands, select) <- shapes
  , a <- pool, b <- pool, let (dividend, divisor) = select a b, divisor /= 0
  ]

refusalChecks :: [(String, Bool)]
refusalChecks =
  let doc = document "quotWord64#" [x,y]
      rhs change = isLeft (project (alterRhs change doc))
      binder change = isLeft (project (alterTop change doc))
  in [ ("Word primitive remains separate", isLeft (project (document "quotWord#" [x,y])))
     , ("Word remainder remains separate", isLeft (project (document "remWord#" [x,y])))
     , ("Word formal remains separate", rhs (\case r@AstClosure {} -> r {closureArgs =
         [AstBinder x [AstRep "word"] Nothing, AstBinder y [AstRep "word64"] Nothing]}; r -> r))
     , ("Word result remains separate", rhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word"]}; r -> r))
     , ("Word body result remains separate", rhs (\case r@AstClosure {} -> r {closureBody =
         AstOp (PrimOp "quotWord64#") [AstVar x,AstVar y] [AstRep "word"] Nothing}; r -> r))
     , ("signed Int64 primitive is separate", isLeft (project (document "quotInt64#" [x,y])))
     , ("signed Int64 remainder is separate", isLeft (project (document "remInt64#" [x,y])))
     , ("wanted namespace refuses", isLeft (projectWord64QuotRemPlan
         (wanted {wwNs = "f"}) method hashDoc hashSource doc))
     , ("top parent refuses", binder (\b -> b {binderIdent = top {identParent = Just "Parent"}}))
     , ("ordinal-free local operand refuses", isLeft
         (project (document "quotWord64#" [x {identOrdinal = Nothing},y])))
     , ("multi-result body refuses", rhs (\case r@AstClosure {} -> r {closureBody =
         AstOp (PrimOp "quotWord64#") [AstVar x,AstVar y]
           [AstRep "word64",AstRep "word64"] Nothing}; r -> r))
     , ("missing worker", isLeft (projectWord64QuotRemPlan (wanted {wwName = "missing"}) method hashDoc hashSource doc))
     , ("bad bank X", isLeft (projectWord64QuotRemPlan wanted (method {msBankX = 1}) hashDoc hashSource doc))
     , ("bad bank Y", isLeft (projectWord64QuotRemPlan wanted (method {msBankY = 2}) hashDoc hashSource doc))
     , ("bad owner", isLeft (projectWord64QuotRemPlan wanted (method {msOwner = "hs/other/Main"}) hashDoc hashSource doc))
     , ("noncanonical method", isLeft (projectWord64QuotRemPlan wanted (method {msName = "b07"}) hashDoc hashSource doc))
     , ("short doc hash", isLeft (projectWord64QuotRemPlan wanted method "bad" hashSource doc))
     , ("short source hash", isLeft (projectWord64QuotRemPlan wanted method hashDoc "bad" doc))
     , ("wrong version", isLeft (project (doc {astVersion = "2.1-draft"})))
     , ("wrong document module", isLeft (project (doc {astModule = "Other"})))
     , ("duplicate selected tops", isLeft (project (doc {astItems = astItems doc ++ astItems doc})))
     , ("string shadows selected identity", isLeft (project (doc {astItems =
         AstString (AstBinder top [AstRep "addr"] (Just False)) "00" : astItems doc})))
     , ("empty group", isLeft (project (doc {astItems = AstBindGroup False [] : astItems doc})))
     , ("missing top export", binder (\b -> b {binderExported = Nothing}))
     , ("wrong top rep", binder (\b -> b {binderReps = [AstRep "word64"]}))
     , ("qualified operand not local", isLeft (project (document "quotWord64#" [top,y])))
     , ("operand ordinal mismatch", isLeft (project (document "quotWord64#" [x {identOrdinal = Just 9},y])))
     , ("operand ordinal above bound", isLeft (project (document "quotWord64#" [x {identOrdinal = Just 2147483648},y])))
     , ("operand name mismatch", isLeft (project (document "quotWord64#" [x {identName = "other"},y])))
     , ("operand parent mismatch", isLeft (project (document "quotWord64#" [x {identParent = Just ""},y])))
     , ("operand arity", isLeft (project (document "quotWord64#" [x])))
     , ("captured free variable", rhs (\case r@AstClosure {} -> r {closureFree = [x]}; r -> r))
     , ("updateable closure", rhs (\case r@AstClosure {} -> r {closureUpdate = "updatable"}; r -> r))
     , ("wrong result", rhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word"]}; r -> r))
     , ("dead_end present", rhs (\case r@AstClosure {} -> r {closureDeadEnd = Just False}; r -> r))
     , ("one formal", rhs (\case r@AstClosure {} -> r {closureArgs = take 1 (closureArgs r)}; r -> r))
     , ("formal alias", rhs (\case r@AstClosure {} -> r {closureArgs = replicate 2 (AstBinder x [AstRep "word64"] Nothing)}; r -> r))
     , ("formal Int64 rep", rhs (\case r@AstClosure {} -> r {closureArgs =
         [AstBinder x [AstRep "int64"] Nothing, AstBinder y [AstRep "word64"] Nothing]}; r -> r))
     , ("formal export", rhs (\case r@AstClosure {} -> r {closureArgs =
         [AstBinder x [AstRep "word64"] (Just False), AstBinder y [AstRep "word64"] Nothing]}; r -> r))
     , ("body Int64 result", rhs (\case r@AstClosure {} -> r {closureBody =
         AstOp (PrimOp "quotWord64#") [AstVar x,AstVar y] [AstRep "int64"] Nothing}; r -> r))
     , ("literal operand", rhs (\case r@AstClosure {} -> r {closureBody =
         AstOp (PrimOp "quotWord64#") [AstVar x,AstLitArg (NumberLiteral "word64" "1")] [AstRep "word64"] Nothing}; r -> r))
     ]

mutationChecks :: [(String, Bool)]
mutationChecks = case (project (document "quotWord64#" [x,y]), project (document "remWord64#" [x,y])) of
  (Right q, Right r) ->
    [ ("zero divisor model refuses, never an executed compatibility case",
        physical q 7 0 == Nothing && physical r 7 0 == Nothing)
    , ("quotient/remainder opcode swap discriminates", let bad = q {pCode =
        map (\op -> if op == OLUDiv then OLURem else op) (pCode q)}
        in physical bad 100 7 /= Just (14,4))
    , ("bank swap discriminates", let bad = q {pCode = case pCode q of
        a:b:c:OLdcInt 0:e:f:g:h:OLdcInt 1:rest ->
          a:b:c:OLdcInt 1:e:f:g:h:OLdcInt 0:rest
        ops -> ops}
        in physical bad 100 7 /= Just (14,4))
    , ("old v1.12 gate refuses new unsigned operation", isLeft (validatePlan
        (q {pAdmission = (pAdmission q) {aGate = planGateV112}})))
    , ("uninitialized local refuses", isLeft (validatePlan
        (q {pCode = OLabel "entry" [0,1] : OLLoad 6 : drop 1 (pCode q)})))
    , ("instruction cap refuses", isLeft (validatePlan (q {pCode = pCode q ++ replicate 65 OIReturn})))
    ]
  _ -> [("projector required for mutation controls", False)]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = geometryChecks ++ modelChecks ++ refusalChecks ++ mutationChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if all snd checks
    then putStrLn ("Native unsigned Word64 quot/rem: " ++ show (length checks) ++ " controls passed")
    else exitFailure
