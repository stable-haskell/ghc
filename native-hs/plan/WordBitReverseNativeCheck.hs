-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic source-plan check with an independent bit-scan oracle.
-- Original GHC and native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Either (isLeft)
import Data.Word (Word64)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import WordBitReverseNative (projectWordBitReverseNativePlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawBitReverse" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v"
  "rawBitReverse" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)

formal :: AstBinder
formal = AstBinder formalID [AstRep "word"] Nothing

body :: AstExpr
body = AstOp (PrimOp "bitReverse#") [AstVar formalID] [AstRep "word"] Nothing

document :: AstDoc
document = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal] body
      (Just [AstRep "word"]) Nothing)]] [] [] []

project :: AstDoc -> Either String Plan
project = projectWordBitReverseNativePlan wanted method docHash sourceHash

accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Right plan -> validatePlan plan == Right () && predicate plan
  Left _ -> False

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Right decoded -> decoded == plan && validatePlan decoded == Right ()
  Left _ -> False

mapTop :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
mapTop change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) =
      AstBindGroup recursive [AstBind (change binder) rhs | AstBind binder rhs <- binds]
    item (AstString binder bytes) = AstString (change binder) bytes

mapRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) =
      AstBindGroup recursive [AstBind binder (change rhs) | AstBind binder rhs <- binds]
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

changeGate :: String -> Plan -> Plan
changeGate gate plan = plan {pAdmission = (pAdmission plan) {aGate = gate}}

expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLReverse, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
  ]

data StackValue = Fiber | Bank | Index Integer | WordValue Word64
  deriving (Eq, Show)

-- Interpret only the fixed plan vocabulary emitted by this projector.
physical :: Plan -> Word64 -> Maybe Word64
physical plan input = go (pCode plan) [] [] input
  where
    go [OIReturn] [Index 2] _ result = Just result
    go (OLabel _ _ : rest) stack locals result = go rest stack locals result
    go (OALoad 1 : rest) stack locals result = go rest (Fiber : stack) locals result
    go (OGetField : rest) (Fiber : stack) locals result = go rest (Bank : stack) locals result
    go (OLdcInt index : rest) stack locals result =
      go rest (Index index : stack) locals result
    go (OLALoad : rest) (Index 0 : Bank : stack) locals result =
      go rest (WordValue result : stack) locals result
    go (OLStore slot : rest) (WordValue value : stack) locals result =
      go rest stack ((slot, value) : filter ((/= slot) . fst) locals) result
    go (OLLoad slot : rest) stack locals result = do
      value <- lookup slot locals
      go rest (WordValue value : stack) locals result
    go (OLReverse : rest) (WordValue value : stack) locals result =
      go rest (WordValue (reversePhysical value) : stack) locals result
    go (OLAStore : rest) (WordValue value : Index 0 : Bank : stack) locals _ =
      go rest stack locals value
    go _ _ _ _ = Nothing

reversePhysical :: Word64 -> Word64
reversePhysical value = go 0 ([0 .. 63] :: [Int])
  where
    -- Total: explicit strict recursion over the bit positions (no bare 'foldl'').
    go :: Word64 -> [Int] -> Word64
    go acc [] = acc
    go acc (bit : rest) =
      let acc' = shiftL acc 1 .|. ((shiftR value bit) .&. 1)
      in acc' `seq` go acc' rest

-- Independent oracle: build the reversed value from extracted base-2 digits.
reference :: Word64 -> Word64
reference value = fromInteger (go 0 (digits 64 (toInteger value)))
  where
    -- Total: explicit strict recursion over the base-2 digits (no bare 'foldl'').
    go :: Integer -> [Integer] -> Integer
    go acc [] = acc
    go acc (bit : rest) =
      let acc' = acc * 2 + bit
      in acc' `seq` go acc' rest
    digits :: Int -> Integer -> [Integer]
    digits 0 _ = []
    digits count n = mod n 2 : digits (count - 1) (div n 2)

fixtureInputs :: [Word64]
fixtureInputs =
  [ 0, maxBound, 1, 2, 4, 8, 0x8000000000000000, 0x4000000000000000
  , 0xffffffff, 0x100000000, 0xffffffff00000000, 0x00000000ffffffff
  , 0x0123456789abcdef, 0xfedcba9876543210, 0x5555555555555555
  , 0xaaaaaaaaaaaaaaaa, 0x8000000000000001, 0x7ffffffffffffffe
  ] ++ concat [[shiftL 1 bit, complement (shiftL 1 bit)] | bit <- [0 .. 63]]
    ++ map fromInteger (take 64 (iterate next 123456789))
  where
    next n = mod (n * 6364136223846793005 + 1442695040888963407)
      18446744073709551616

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact v1.12 fixed 16-op plan", accepted document (\p ->
      pCode p == expectedCode && length (pCode p) == 16))
  , ("validates and raw-encodes/decodes identically", accepted document roundTrip)
  , ("full provenance and target bindings", accepted document (\p ->
      pWorker p == WorkerIdent "main" "Main" "rawBitReverse" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7"
        && pDocHash p == docHash && pSrcHash p == sourceHash
        && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV112))
  , ("top optional ordinal zero remains valid", accepted
      (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) document)
      roundTrip)
  , ("current unprofiled closure marker remains valid", accepted
      (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; other -> other) document) roundTrip)
  , ("slots, reserved pair, and unchanged instruction cap", accepted document (\p ->
      pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved p == exactReserved && limitMaxInstructions == 64
        && length (pCode p) <= limitMaxInstructions))
  , ("full 64-bit oracle corpus", accepted document (\p -> all
      (\input -> physical p input == Just (reference input)) fixtureInputs))
  ]

refusalChecks :: [(String, Bool)]
refusalChecks =
  [ ("wanted namespace", isLeft (projectWordBitReverseNativePlan
      (wanted {wwNs = "f"}) method docHash sourceHash document))
  , ("top identity namespace", isLeft (project (mapTop
      (\b -> b {binderIdent = topID {identNamespace = "f"}}) document)))
  , ("wanted worker name", isLeft (projectWordBitReverseNativePlan
      (wanted {wwName = "other"}) method docHash sourceHash document))
  , ("wrong method owner", isLeft (projectWordBitReverseNativePlan wanted
      (method {msOwner = "other/Owner"}) docHash sourceHash document))
  , ("wrong bank", isLeft (projectWordBitReverseNativePlan wanted
      (method {msBankX = 1}) docHash sourceHash document))
  , ("noncanonical method target", isLeft (projectWordBitReverseNativePlan wanted
      (method {msName = "b07"}) docHash sourceHash document))
  , ("bad document hash", isLeft (projectWordBitReverseNativePlan wanted method
      "short" sourceHash document))
  , ("bad source hash", isLeft (projectWordBitReverseNativePlan wanted method
      docHash "short" document))
  , ("formal identifier differs from direct operand", isLeft (project
      (setBody (AstOp (PrimOp "bitReverse#")
        [AstVar (formalID {identName = "another"})] [AstRep "word"] Nothing) document)))
  , ("non-Word formal", isLeft (project (mapFormal
      (\b -> b {binderReps = [AstRep "word64"]}) document)))
  , ("non-Word closure result", isLeft (project (mapRhs
      (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word64"]}; other -> other) document)))
  , ("non-Word body result", isLeft (project (setBody
      (AstOp (PrimOp "bitReverse#") [AstVar formalID] [AstRep "word64"] Nothing)
      document)))
  , ("wrong primop formal representation", isLeft (project (mapFormal
      (\b -> b {binderReps = [AstRep "int"]}) document)))
  , ("bitReverse8# belongs to its own family", isLeft (project (setBody
      (AstOp (PrimOp "bitReverse8#") [AstVar formalID] [AstRep "word"] Nothing)
      document)))
  , ("bitReverse16# belongs to its own family", isLeft (project (setBody
      (AstOp (PrimOp "bitReverse16#") [AstVar formalID] [AstRep "word"] Nothing)
      document)))
  , ("bitReverse32# belongs to its own family", isLeft (project (setBody
      (AstOp (PrimOp "bitReverse32#") [AstVar formalID] [AstRep "word"] Nothing)
      document)))
  , ("bitReverse64# belongs to its own family", isLeft (project (setBody
      (AstOp (PrimOp "bitReverse64#") [AstVar formalID] [AstRep "word"] Nothing)
      document)))
  , ("zero-argument closure", isLeft (project (mapRhs
      (\case r@AstClosure {} -> r {closureArgs = []}; other -> other) document)))
  , ("two-argument closure", isLeft (project (mapRhs
      (\case r@AstClosure {} -> r {closureArgs = [formal, formal]}; other -> other)
      document)))
  , ("capturing closure", isLeft (project (mapRhs
      (\case r@AstClosure {} -> r {closureFree = [formalID]}; other -> other) document)))
  , ("profiling closure", isLeft (project (mapRhs
      (\case r@AstClosure {} -> r {closureCcs = "caf"}; other -> other) document)))
  , ("dead-end closure", isLeft (project (mapRhs
      (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; other -> other)
      document)))
  , ("body is not direct", isLeft (project (setBody (AstTick "source" body) document)))
  , ("wrong version", isLeft (project (document {astVersion = "2.1"})))
  , ("wrong unit", isLeft (project (document {astUnit = "other"})))
  , ("wrong module", isLeft (project (document {astModule = "Other"})))
  , ("v1.2 refuses typed lreverse", case project document of
      Right plan -> isLeft (validatePlan (changeGate planGateV12 plan))
      Left _ -> False)
  , ("v1.2 refuses raw lreverse", case project document of
      Right plan -> isLeft (parseJson (encodePlan (changeGate planGateV12 plan))
        >>= decodePlan)
      Left _ -> False)
  , ("unchanged 64-op hard cap", case project document of
      Right plan -> isLeft (validatePlan (plan
        {pCode = pCode plan ++ replicate 65 (OLdcLong 0)}))
      Left _ -> False)
  ]

modelChecks :: [(String, Bool)]
modelChecks = case project document of
  Left _ -> [("base plan projects before model", False)]
  Right plan ->
    [ ("independent full-word bit reversal " ++ show input,
        physical plan input == Just (reference input))
    | input <- fixtureInputs
    ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if all snd checks
    then putStrLn ("Native generic Word bit reverse: " ++ show (length checks) ++ " controls passed")
    else exitFailure
