-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the pure closed-body adapter: every pure
-- physical 'PlanModel.Op' maps to its exact 'FinishedOp' carrier op,
-- tail-transfer and frame ops refuse with their owning seam, identity
-- and label annexes refuse on disagreement, and representative
-- classified bodies (scalar, case, local-join, quotient families)
-- adapt end to end: plan validation, adaptation, finished validation,
-- and canonical round-trips with byte identity. Hand-built plans only:
-- lane projectors live outside this tree. No fixture or JVM execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedBodyAdapter (adaptPureBody, adaptPureOp)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , encodeFinishedMethod
  , parseFinishedMethod
  , validateFinishedMethod
  )
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , ReservedSlot (..)
  , SlotDecl (..)
  , SlotType (..)
  , TargetBinding (..)
  , WorkerIdent (..)
  , planGate
  , planGateV11
  , planGateV12
  , planGateV13
  , planGateV14
  , planGateV16
  , planGateV18
  , planGateV19
  , planGateV110
  , planGateV112
  , planGateV113
  , validatePlan
  )

main :: IO ()
main = do
  opMappingRows
  opRefusalRows
  bodyRefusalRows
  positiveBodies
  putStrLn "FinishedBodyAdapterCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

vIdent :: LM.Identity
vIdent = LM.Identity "binding" "u" "M" "w" "v" Nothing Nothing

pools :: ([LM.Identity], [(LM.Identity, Integer)])
pools = ([vIdent], [(vIdent, 7)])

reservedSlots :: [ReservedSlot]
reservedSlots =
  [ ReservedSlot 0 1 TyRef "receiver"
  , ReservedSlot 1 1 TyRef "fiber"
  ]

mkPlan :: String -> [SlotDecl] -> [Op] -> Plan
mkPlan gate slots code =
  Plan
    (WorkerIdent "u" "M" "w" "v")
    (MethodRef "hs/u/M" "b7")
    docHash
    srcHash
    reservedSlots
    slots
    code
    (Admission (WorkerIdent "u" "M" "w" "v") docHash srcHash gate)

longSlots :: [SlotDecl]
longSlots = [SlotDecl 2 2 TyLong]

-- | One Fiber word-bank read of bank @idx@: the canonical
-- @aload 1, getfield w, ldc idx, laload@ template.
bankRead :: Int -> [Op]
bankRead idx = [OALoad 1, OGetField, OLdcInt (toInteger idx), OLALoad]

-- | Complete canonical result write plus the frozen return: bank @w0@
-- from slot 2, then @ldc_int 2, ireturn@.
bankTail :: [Op]
bankTail =
  [ OALoad 1, OGetField, OLdcInt 0, OLLoad 2, OLAStore
  , OLdcInt 2, OIReturn
  ]

-- | Scalar long arithmetic: add, sub, mul chained through slot 2.
planArith :: Plan
planArith = mkPlan planGate longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLAdd, OLStore 2]
    ++ bankRead 1 ++ [OLLoad 2, OLSub, OLStore 2]
    ++ [OLLoad 2] ++ bankRead 0 ++ [OLMul, OLStore 2]
    ++ bankTail
  )

-- | Case family: @lcmp@ plus @ifeq@, LONG 0\/1 constants per arm.
planCmpEq :: Plan
planCmpEq = mkPlan planGate longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLCmp, OIfeq "t"]
    ++ [OLdcLong 0, OLStore 2, OGoto "done"]
    ++ [OLabel "t" [0, 1], OLdcLong 1, OLStore 2]
    ++ [OLabel "done" [0, 1, 2]]
    ++ bankTail
  )

-- | Case family: @lcmp@ plus @iflt@, LONG 0\/1 constants per arm.
planCmpLt :: Plan
planCmpLt = mkPlan planGate longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLCmp, OIflt "t"]
    ++ [OLdcLong 0, OLStore 2, OGoto "done"]
    ++ [OLabel "t" [0, 1], OLdcLong 1, OLStore 2]
    ++ [OLabel "done" [0, 1, 2]]
    ++ bankTail
  )

-- | Bit family under the v1.1 gate: and, or, xor.
planBit :: Plan
planBit = mkPlan planGateV11 longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLAnd, OLStore 2]
    ++ [OLLoad 2] ++ bankRead 0 ++ [OLOr, OLStore 2]
    ++ [OLLoad 2] ++ bankRead 1 ++ [OLXor, OLStore 2]
    ++ bankTail
  )

-- | Shift family under the v1.2 gate: literal 0..63 counts.
planShift :: Plan
planShift = mkPlan planGateV12 longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ [OLdcInt 3, OLShl, OLStore 2]
    ++ [OLLoad 2, OLdcInt 1, OLShr, OLStore 2]
    ++ [OLLoad 2, OLdcInt 63, OLUShr, OLStore 2]
    ++ bankTail
  )

-- | Dynamic-count shift under the v1.3 gate: @lload, l2i, shift@.
planDynShift :: Plan
planDynShift = mkPlan planGateV13 longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ [OLStore 2]
    ++ bankRead 1 ++ [OLLoad 2, OL2I, OLShl, OLStore 2]
    ++ bankTail
  )

-- | Reversal family under the v1.12 gate: the fixed @Long.reverse@ call.
planReverse :: Plan
planReverse = mkPlan planGateV112 longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ [OLReverse, OLStore 2]
    ++ bankTail
  )

-- | Quotient family under the v1.13 gate: unsigned quot and rem.
planQuotRem :: Plan
planQuotRem = mkPlan planGateV113 longSlots
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLUDiv, OLStore 2]
    ++ [OLLoad 2] ++ bankRead 1 ++ [OLURem, OLStore 2]
    ++ bankTail
  )

-- | FP add under the v1.4 gate with the zero-extending float return
-- template (@float_to_raw_int_bits, i2l, ldc 4294967295, land@).
planFpAdd :: Plan
planFpAdd = mkPlan planGateV14 longSlots
  ( [OLabel "e" [0, 1], OLdcInt 1065353216, OIntBitsToFloat
    , OLdcInt 1073741824, OIntBitsToFloat, OFAdd
    ]
    ++ fpReturn
  )

-- | FP multiply plus division under the v1.8 gate, double lane.
planFpDiv :: Plan
planFpDiv = mkPlan planGateV18 longSlots
  ( [ OLabel "e" [0, 1]
    , OLdcLong 4607182418800017408, OLongBitsToDouble
    , OLdcLong 4611686018427387904, OLongBitsToDouble
    , ODMul, ODoubleToRawLongBits, OLStore 2
    , OLLoad 2, OLongBitsToDouble
    , OLdcLong 4607182418800017408, OLongBitsToDouble
    , ODDiv, ODoubleToRawLongBits, OLStore 2
    ]
    ++ bankTail
  )

-- | FP conversions under the v1.9 gate: @f2d@ then @d2f@.
planFpConv :: Plan
planFpConv = mkPlan planGateV19 longSlots
  ( [ OLabel "e" [0, 1], OLdcInt 1065353216, OIntBitsToFloat
    , OFF2d, OD2f
    ]
    ++ fpReturn
  )

-- | FP square root under the v1.10 gate: the fixed @Math.sqrt@ call.
planFpSqrt :: Plan
planFpSqrt = mkPlan planGateV110 longSlots
  ( [ OLabel "e" [0, 1]
    , OLdcLong 4607182418800017408, OLongBitsToDouble
    , ODSqrt, ODoubleToRawLongBits, OLStore 2
    ]
    ++ bankTail
  )

-- | Raw-float return through the frozen template: the Int on the stack
-- becomes the zero-extended LONG result word.
fpReturn :: [Op]
fpReturn =
  [ OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 2 ]
  ++ bankTail

-- | FP comparison family under the v1.6 gate: all four comparisons,
-- three banked plus one live branch, LONG 0\/1 constants per arm.
planFpCmp :: Plan
planFpCmp = mkPlan planGateV16 [SlotDecl 2 2 TyLong, SlotDecl 4 1 TyInt, SlotDecl 5 1 TyInt, SlotDecl 6 1 TyInt]
  ( [OLabel "e" [0, 1], OLdcInt 1065353216, OIntBitsToFloat
    , OLdcInt 1073741824, OIntBitsToFloat, OFCmpG, OIStore 4
    , OLdcInt 1065353216, OIntBitsToFloat
    , OLdcInt 1073741824, OIntBitsToFloat, OFCmpL, OIStore 5
    , OLdcLong 4607182418800017408, OLongBitsToDouble
    , OLdcLong 4611686018427387904, OLongBitsToDouble
    , ODCmpG, OIStore 6
    , OLdcLong 4607182418800017408, OLongBitsToDouble
    , OLdcLong 4611686018427387904, OLongBitsToDouble
    , ODCmpL, OIfeq "t"
    ]
    ++ [OLdcLong 0, OLStore 2, OGoto "done"]
    ++ [OLabel "t" [0, 1, 4, 5, 6], OLdcLong 1, OLStore 2]
    ++ [OLabel "done" [0, 1, 2, 4, 5, 6]]
    ++ bankTail
  )

-- | Local-join family: two arms initialize different slots, the join
-- keeps their intersection, and the suffix re-initializes slot 2.
planJoin :: Plan
planJoin = mkPlan planGate [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
  ( [OLabel "e" [0, 1]]
    ++ bankRead 0 ++ bankRead 1 ++ [OLCmp, OIfeq "t"]
    ++ [OLdcLong 5, OLStore 2, OGoto "done"]
    ++ [OLabel "t" [0, 1], OLdcLong 6, OLStore 4, OGoto "done"]
    ++ [OLabel "done" [0, 1]]
    ++ bankRead 0 ++ [OLStore 2]
    ++ bankTail
  )

-- | One resolved tail target for the op-level refusal rows. The
-- adapter refuses before validating the target, so only the shape
-- matters here.
tailTarget :: TargetBinding
tailTarget =
  TargetBinding "binding" "u" "M" "w" "v" Nothing Nothing
    (MethodRef "hs/u/M" "b8") "hs/u/M.class"

-- | Every pure physical op maps to its exact carrier op.
opMappingRows :: IO ()
opMappingRows = do
  mapsTo (OALoad 3) (FLoadRef 3)
  mapsTo (OLLoad 2) (FLoadWord 2)
  mapsTo (OILoad 4) (FLoadInt 4)
  mapsTo (OLStore 2) (FStoreWord 2)
  mapsTo (OIStore 4) (FStoreInt 4)
  mapsTo (OLdcLong 7) (FLdcLong 7)
  mapsTo (OLdcLong (-9223372036854775808)) (FLdcLong (-9223372036854775808))
  mapsTo (OLdcLong 9223372036854775807) (FLdcLong 9223372036854775807)
  mapsTo (OLdcInt 6) (FLdcInt 6)
  mapsTo (OLdcInt (-2147483648)) (FLdcInt (-2147483648))
  mapsTo (OLdcInt 2147483647) (FLdcInt 2147483647)
  mapsTo OGetField (FGetField "ghcjvm.rts.Fiber" "w" "[J")
  mapsTo OLALoad FArrayLoadLong
  mapsTo OLAStore FArrayStoreLong
  mapsTo OLAdd FLAdd
  mapsTo OLSub FLSub
  mapsTo OLMul FLMul
  mapsTo OLCmp FLCmp
  mapsTo OLAnd FLAnd
  mapsTo OLOr FLOr
  mapsTo OLXor FLXor
  mapsTo OLShl FLShl
  mapsTo OLShr FLShr
  mapsTo OLUShr FLUShr
  mapsTo OLReverse (FInvokeStatic "java.lang.Long" "reverse" "(J)J")
  mapsTo OLUDiv (FInvokeStatic "java.lang.Long" "divideUnsigned" "(JJ)J")
  mapsTo OLURem (FInvokeStatic "java.lang.Long" "remainderUnsigned" "(JJ)J")
  mapsTo OL2I FL2I
  mapsTo OIntBitsToFloat (FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F")
  mapsTo OFloatToRawIntBits (FInvokeStatic "java.lang.Float" "floatToRawIntBits" "(F)I")
  mapsTo OLongBitsToDouble (FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D")
  mapsTo ODoubleToRawLongBits (FInvokeStatic "java.lang.Double" "doubleToRawLongBits" "(D)J")
  mapsTo OFAdd FFAdd
  mapsTo ODAdd FDAdd
  mapsTo OFMul FFMul
  mapsTo ODMul FDMul
  mapsTo OFDiv FFDiv
  mapsTo ODDiv FDDiv
  mapsTo OFF2d FF2D
  mapsTo OD2f FD2F
  mapsTo ODSqrt (FInvokeStatic "java.lang.Math" "sqrt" "(D)D")
  mapsTo OI2L FI2L
  mapsTo OFCmpG FFCmpG
  mapsTo OFCmpL FFCmpL
  mapsTo ODCmpG FDCmpG
  mapsTo ODCmpL FDCmpL
  mapsTo (OIfeq "t") (FIfEq "t")
  mapsTo (OIflt "u") (FIfLt "u")
  mapsTo (OGoto "done") (FGoto "done")
  mapsTo (OLabel "e" [0, 1]) (FLabel "e")
  mapsTo OIReturn FIReturn
  where
    mapsTo op want =
      assert ("maps " ++ show op) (adaptPureOp op == Right want)

-- | Tail-transfer and frame ops refuse at op level with their seam.
opRefusalRows :: IO ()
opRefusalRows = do
  assert "get_own_info refuses" (isLeft (adaptPureOp (OGetOwnInfo tailTarget)))
  assert "put_next refuses" (isLeft (adaptPureOp OPutNext))
  assert "reserve refuses" (isLeft (adaptPureOp (OReserve 1 1)))
  assert "reserve_failed refuses" (isLeft (adaptPureOp OReserveFailed))
  assert "push_w refuses" (isLeft (adaptPureOp OPushW))
  assert "push_info refuses" (isLeft (adaptPureOp OPushInfo))
  assert "pop_info refuses" (isLeft (adaptPureOp OPopInfo))
  assert "pop_w refuses" (isLeft (adaptPureOp OPopW))
  assert "get_callee_info refuses" (isLeft (adaptPureOp (OGetCalleeInfo tailTarget)))
  assert "resume_info refuses" (isLeft (adaptPureOp (OResumeInfo "return_point")))
  assert "ldc_int above int32 refuses" (isLeft (adaptPureOp (OLdcInt 2147483648)))
  assert "ldc_int below int32 refuses" (isLeft (adaptPureOp (OLdcInt (-2147483649))))
  assert "ldc_long above int64 refuses" (isLeft (adaptPureOp (OLdcLong 9223372036854775808)))
  assert "ldc_long below int64 refuses" (isLeft (adaptPureOp (OLdcLong (-9223372036854775809))))

-- | Body-level annex and validation refusals.
bodyRefusalRows :: IO ()
bodyRefusalRows = do
  let otherName = LM.Identity "binding" "u" "M" "other" "v" Nothing Nothing
      tyconEnt = LM.Identity "tycon" "u" "M" "w" "v" Nothing Nothing
      bigOrd = LM.Identity "binding" "u" "M" "w" "v" (Just 2147483648) Nothing
  assert "identity name disagreement refuses"
    (isLeft (adaptPureBody otherName 7 [] planArith))
  assert "non-binding entity refuses"
    (isLeft (adaptPureBody tyconEnt 7 [] planArith))
  assert "oversized ord refuses"
    (isLeft (adaptPureBody bigOrd 7 [] planArith))
  assert "label disagreement refuses"
    (isLeft (adaptPureBody vIdent 8 [] planArith))
  assert "empty code refuses"
    (isLeft (adaptPureBody vIdent 7 [] (planArith { pCode = [] })))

-- | Every representative body adapts end to end.
positiveBodies :: IO ()
positiveBodies = do
  arith <- checkAdapted "arith" planArith
  assert "ladd present" (FLAdd `elem` fmCode arith)
  assert "lsub present" (FLSub `elem` fmCode arith)
  assert "lmul present" (FLMul `elem` fmCode arith)
  cmpEq <- checkAdapted "cmpeq" planCmpEq
  assert "lcmp present" (FLCmp `elem` fmCode cmpEq)
  assert "ifeq present" (FIfEq "t" `elem` fmCode cmpEq)
  cmpLt <- checkAdapted "cmplt" planCmpLt
  assert "iflt present" (FIfLt "t" `elem` fmCode cmpLt)
  bit <- checkAdapted "bit" planBit
  assert "land present" (FLAnd `elem` fmCode bit)
  assert "lor present" (FLOr `elem` fmCode bit)
  assert "lxor present" (FLXor `elem` fmCode bit)
  shift <- checkAdapted "shift" planShift
  assert "lshl present" (FLShl `elem` fmCode shift)
  assert "lshr present" (FLShr `elem` fmCode shift)
  assert "lushr present" (FLUShr `elem` fmCode shift)
  dynShift <- checkAdapted "dynshift" planDynShift
  assert "l2i present" (FL2I `elem` fmCode dynShift)
  rev <- checkAdapted "reverse" planReverse
  assert "reverse call present"
    (FInvokeStatic "java.lang.Long" "reverse" "(J)J" `elem` fmCode rev)
  quotRem <- checkAdapted "quotrem" planQuotRem
  assert "divideUnsigned present"
    (FInvokeStatic "java.lang.Long" "divideUnsigned" "(JJ)J" `elem` fmCode quotRem)
  assert "remainderUnsigned present"
    (FInvokeStatic "java.lang.Long" "remainderUnsigned" "(JJ)J" `elem` fmCode quotRem)
  fpAdd <- checkAdapted "fpadd" planFpAdd
  assert "fadd present" (FFAdd `elem` fmCode fpAdd)
  assert "intBitsToFloat present"
    (FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F" `elem` fmCode fpAdd)
  fpDiv <- checkAdapted "fpdiv" planFpDiv
  assert "dmul present" (FDMul `elem` fmCode fpDiv)
  assert "ddiv present" (FDDiv `elem` fmCode fpDiv)
  fpConv <- checkAdapted "fpconv" planFpConv
  assert "f2d present" (FF2D `elem` fmCode fpConv)
  assert "d2f present" (FD2F `elem` fmCode fpConv)
  fpSqrt <- checkAdapted "fpsqrt" planFpSqrt
  assert "sqrt present"
    (FInvokeStatic "java.lang.Math" "sqrt" "(D)D" `elem` fmCode fpSqrt)
  fpCmp <- checkAdapted "fpcmp" planFpCmp
  assert "fcmpg present" (FFCmpG `elem` fmCode fpCmp)
  assert "fcmpl present" (FFCmpL `elem` fmCode fpCmp)
  assert "dcmpg present" (FDCmpG `elem` fmCode fpCmp)
  assert "dcmpl present" (FDCmpL `elem` fmCode fpCmp)
  joinBody <- checkAdapted "join" planJoin
  assert "join lcmp present" (FLCmp `elem` fmCode joinBody)
  assert "join ifeq present" (FIfEq "t" `elem` fmCode joinBody)
  assert "join goto present" (FGoto "done" `elem` fmCode joinBody)

-- | Adapt one representative body end to end: the plan validates,
-- the adapter maps it, the finished carrier validates against its
-- own declaration, and the canonical bytes round-trip with byte
-- identity. Returns the adapted method for op-presence asserts.
checkAdapted :: String -> Plan -> IO FinishedMethod
checkAdapted ctx plan = do
  case validatePlan plan of
    Left why -> ioError (userError (ctx ++ ": plan refused: " ++ why))
    Right () -> pure ()
  adapted <- case adaptPureBody vIdent 7 [] plan of
    Left why -> ioError (userError (ctx ++ ": adapter refused: " ++ why))
    Right method -> pure method
  let (provided, labelMap) = pools
  case validateFinishedMethod provided labelMap [adapted] adapted of
    Left why -> ioError (userError (ctx ++ ": finished validation refused: " ++ why))
    Right () -> pure ()
  let text = encodeFinishedMethod adapted
  back <- case parseFinishedMethod text of
    Left why -> ioError (userError (ctx ++ ": round-trip refused: " ++ why))
    Right method -> pure method
  assert (ctx ++ ": round-trips") (back == adapted)
  assert (ctx ++ ": re-encodes byte-identically") (encodeFinishedMethod back == text)
  pure adapted
