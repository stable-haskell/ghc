-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the additive finished-method carrier: canonical
-- round-trips with byte identity, strict decode refusals, and
-- validation agreement for the slice-1 vocabulary. The positive case
-- is an illustrative entry/resume pair exercising labels, the Fiber
-- field triple, the generated infos array, object creation, the
-- admitted allocation charge and typed returns; exact RTS call
-- sequences for real closures are owned by the lowering lane once its
-- Codegen grounding lands, not by this vocabulary probe. No fixture
-- or JVM execution.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import PlanModel (renderJson)

main :: IO ()
main = do
  positiveRoundTrip
  constructorTagRoundTrip
  r2ReadWindows
  w1ReadWindows
  savedRefPopWindows
  spinePopWindows
  spineScopeEncoding
  moduleTablesAdmit
  refusalRows
  validationRows
  applicationCarrierControls
  mvarForkAdmission
  capturedThunkGate
  ordinarySiblingCarrier
  strictAllocTargetGeometry
  catchPushAdmission
  boolPushAdmission
  atomicEntryAdmission
  stagedApplyGuard
  constructedPapStaging
  sharedEmptyPapStaging
  tvarObserveWindow
  forceTvCarryWindow
  byteStoreRow
  threadIdStatusCarrier
  intArrayBankRestore
  putStrLn "FinishedMethodCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

unit :: String
unit = "u"

modul :: String
modul = "M"

owner :: String
owner = "hs/u/M"

vIdent :: LM.Identity
vIdent = LM.Identity "binding" unit modul "v" "v" Nothing Nothing

thunkInfo :: MethodInfo
thunkInfo = MethodInfo 0 Thunk "e" 1 0 0 0 0 False

resumeInfo :: MethodInfo
resumeInfo = MethodInfo 1 ReturnPoint "s" 0 1 0 0 0 False

funInfo :: MethodInfo
funInfo = MethodInfo 1 Function "f" 1 0 0 0 0 False

zeroFunInfo :: MethodInfo
zeroFunInfo = MethodInfo 1 Function "f" 0 0 0 0 0 False

-- | Illustrative entry/resume pair: the entry pushes the resume info
-- and banks a word, the resume allocates a constructor payload,
-- charges it, and returns the reference. The entry tail also
-- exercises the slice-2 vocabulary: a two-way @ifne@ dispatch, int
-- and long arithmetic with @pop@, and a reference bank store.
sampleMethod :: FinishedMethod
sampleMethod = FinishedMethod
  vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
  [thunkInfo, resumeInfo]
  [ FLabel "e"
  , FLoadRef 1
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 1
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 20
  , FLdcLong 7
  , FArrayStoreLong
  , FLdcInt 5
  , FLdcInt 6
  , FIAdd
  , FPop
  , FLdcInt 6
  , FI2L
  , FLdcLong 7
  , FLMul
  , FPop2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 1
  , FArrayStore
  , FLdcInt 0
  , FIfNe "s"
  , FGoto "s"
  , FLabel "s"
  , FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLdcInt 3
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(I)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
  , FAReturn
  ]

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

-- | The scaffold-table vocabulary: import/static reads and Pap
-- construction validate with the exact Codegen triples, then return
-- the continue word.
tableMethod :: FinishedMethod
tableMethod = FinishedMethod
  vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
  [thunkInfo, funInfo]
  [ FLabel "e"
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FPop
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 1
  , FArrayLoad
  , FPop
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 1
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FPop
  , FLdcInt 0
  , FIfNe "s"
  , FGoto "s"
  , FLabel "s"
  , FLdcInt 0
  , FIReturn
  ]

constructorTagCode :: [FinishedOp]
constructorTagCode =
  [ FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.Con"
  , conInfoOp
  , infoTagOp
  , FStoreInt 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FLoadInt 2
  , FI2L
  , FArrayStoreLong
  -- The constructor tag is a value, not an RTS block status. Preserve it
  -- in the word bank and return Abi.RETURN (2) to the scheduler.
  , FLdcInt 2
  , FIReturn
  ]

conInfoOp, infoTagOp :: FinishedOp
conInfoOp = FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
infoTagOp = FGetField "ghcjvm.rts.Info" "tag" "I"

constructorTagMethod :: FinishedMethod
constructorTagMethod = sampleMethod
  { fmInfos = [thunkInfo]
  , fmMaxLocals = 3
  , fmCode = constructorTagCode
  }

-- | A genuine fiber-next write: the stack before @putfield@ is exactly
-- the @Fiber@ receiver and the loaded @Info@ value, consumed cleanly
-- before the @CONTINUE@ word returns as an int.
putMethod :: FinishedMethod
putMethod = sampleMethod
  { fmCode =
    [ FLabel "e"
    , FLoadRef 1
    , FLoadRef 0
    , FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 0, FArrayLoad
    , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
    , FLdcInt 0, FIReturn
    ]
  }

moduleTablesAdmit :: IO ()
moduleTablesAdmit = do
  let text = encodeFinishedMethod tableMethod
  case parseFinishedMethod text of
    Left why -> ioError (userError ("table method refused: " ++ why))
    Right back -> do
      assert "table method round-trips" (back == tableMethod)
      assert "table method re-encodes byte-identically"
        (encodeFinishedMethod back == text)
      let (provided, labelMap) = pools
      assert "table method validates against its own declaration"
        (validateFinishedMethod provided labelMap [back] back == Right ())
  let readCon = [FLoadRef 0,FGetField owner "cons" "[Lghcjvm/rts/Info;",FLdcInt 0,FArrayLoad,FPop,FLdcInt 0,FIReturn]
      valid code = let m = sampleMethod {fmCode=code}
                   in validateFinishedMethod (fst pools) (snd pools) [m] m == Right ()
  assert "constructor Info table has a literal read window" (valid readCon)
  assert "constructor table array cannot escape"
    (not (valid [FLoadRef 0,FGetField owner "cons" "[Lghcjvm/rts/Info;",FPop,FLdcInt 0,FIReturn]))
  assert "constructor table cannot be mutated"
    (not (valid [FLoadRef 0,FLoadRef 0,FPutField owner "cons" "[Lghcjvm/rts/Info;",FLdcInt 0,FIReturn]))

constructorTagRoundTrip :: IO ()
constructorTagRoundTrip = do
  let text = encodeFinishedMethod constructorTagMethod
  case parseFinishedMethod text of
    Left why -> ioError (userError ("constructor-tag method refused: " ++ why))
    Right back -> do
      assert "constructor-tag method round-trips" (back == constructorTagMethod)
      assert "constructor-tag method re-encodes byte-identically"
        (encodeFinishedMethod back == text)
      let (provided, labelMap) = pools
      assert "constructor-tag method validates against its binding and label"
        (validateFinishedMethod provided labelMap [back] back == Right ())

pools :: ([LM.Identity], [(LM.Identity, Integer)])
pools = ([vIdent], [(vIdent, 0)])

positiveRoundTrip :: IO ()
positiveRoundTrip = do
  let text = encodeFinishedMethod sampleMethod
  case parseFinishedMethod text of
    Left why -> ioError (userError ("sample method refused: " ++ why))
    Right back -> do
      assert "sample method round-trips" (back == sampleMethod)
      assert "sample method re-encodes byte-identically"
        (encodeFinishedMethod back == text)
      let (provided, labelMap) = pools
      assert "sample method validates"
        (validateFinishedMethod provided labelMap [back] back == Right ())

refusalRows :: IO ()
refusalRows = do
  let text = encodeFinishedMethod sampleMethod
  assert "bad schema refuses" (isLeft (parseFinishedMethod (swap "\"method_schema\":1" "\"method_schema\":2" text)))
  assert "bad profile refuses"
    (isLeft (parseFinishedMethod (swap "mplan-method-v1" "mplan-method-v2" text)))
  assert "unknown op refuses"
    (isLeft (parseFinishedMethod (swap "\"op\":\"dup\"" "\"op\":\"monitorenter\"" text)))
  assert "extra key refuses"
    (isLeft (parseFinishedMethod (swap "\"profile\":" "\"zzz\":1,\"profile\":" text)))
  assert "unknown info kind refuses"
    (isLeft (parseFinishedMethod (swap "\"kind\":\"thunk\"" "\"kind\":\"caf\"" text)))
  assert "function kind parses"
    (case parseFinishedMethod (swap "\"kind\":\"thunk\"" "\"kind\":\"function\"" text) of
      Left why -> error why
      Right back -> case fmInfos back of
        info : _ -> miKind info == Function
        [] -> False)
  assert "bad doc hash refuses"
    (isLeft (parseFinishedMethod (swap docHash (replicate 64 'g') text)))
  assert "missing doc hash refuses"
    (isLeft (parseFinishedMethod (swap ("\"doc_sha256\":\"" ++ docHash ++ "\",") "" text)))
  assert "negative slot refuses"
    (isLeft (parseFinishedMethod (swap "\"slot\":1" "\"slot\":-1" text)))
  assert "oversize method document refuses"
    (isLeft (parseFinishedMethod (replicate (1024 * 1024 + 1) ' ')))

validationRows :: IO ()
validationRows = do
  let (provided, labelMap) = pools
      bad label f = let m = f sampleMethod
        in assert label (isLeft (validateFinishedMethod provided labelMap [m] m))
      code ops m = m { fmCode = ops }
  bad "unresolved binding refuses"
    (\m -> m { fmBinding = LM.Identity "binding" unit modul "missing" "v" Nothing Nothing })
  bad "bad owner refuses" (\m -> m { fmOwner = "Main" })
  bad "bad name refuses" (\m -> m { fmName = "entry" })
  bad "bad descriptor refuses" (\m -> m { fmDescriptor = "(I)I" })
  bad "small max_locals refuses" (\m -> m { fmMaxLocals = 1 })
  bad "empty code refuses" (\m -> m { fmCode = [] })
  bad "undefined goto refuses" (code [FLabel "e", FGoto "nowhere"])
  bad "undefined ifne refuses" (code [FLabel "e", FIfNe "nowhere", FReturn])
  bad "unknown module field refuses"
    (code [FLabel "e", FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;", FReturn])
  bad "putfield to imports refuses"
    (code [FLabel "e", FLoadRef 0, FLoadRef 1, FPutField owner "imports" "[Lghcjvm/rts/Info;", FReturn])
  assert "putfield to fiber next admits"
    (validateFinishedMethod provided labelMap [putMethod] putMethod
      == Right ())
  bad "escaped table array refuses"
    (code [FLabel "e", FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0, FLoadRef 1, FArrayStore, FReturn])
  bad "ofFunction without function info refuses"
    (\_ -> tableMethod { fmInfos = [thunkInfo] })
  bad "ofFunction with formal-0 function refuses"
    (\_ -> tableMethod { fmInfos = [thunkInfo, zeroFunInfo] })
  bad "duplicate label refuses" (code [FLabel "e", FLabel "e", FReturn])
  bad "slot outside max_locals refuses" (code [FLoadRef 2, FReturn])
  bad "unlisted field refuses"
    (code [FGetField "java.lang.System" "out" "Ljava/io/PrintStream;", FReturn])
  assert "wrong checkcast target refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp (FCheckCast "ghcjvm.rts.Con")
        (FCheckCast "example.NotACon") constructorTagCode })))
  assert "constructor cast without typed Fiber.r source refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = drop 1 constructorTagCode })))
  assert "negative Fiber.r bank index refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp (FLdcInt 0) (FLdcInt (-1)) constructorTagCode })))
  assert "Fiber.r bank index outside register capacity refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp (FLdcInt 0) (FLdcInt 64) constructorTagCode })))
  assert "Con.info without checkcast refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp (FCheckCast "ghcjvm.rts.Con")
        (FPop) constructorTagCode })))
  assert "constructor tag int must be stored or returned immediately"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp (FStoreInt 2) FPop constructorTagCode })))
  assert "bad Con.info descriptor refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp conInfoOp
        (FGetField "ghcjvm.rts.Con" "info" "Ljava/lang/Object;") constructorTagCode })))
  assert "bad Info.tag descriptor refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp infoTagOp
        (FGetField "ghcjvm.rts.Info" "tag" "J") constructorTagCode })))
  assert "putfield to Con refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp conInfoOp
        (FPutField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;") constructorTagCode })))
  assert "putfield to Info refuses"
    (isLeft (validateFinishedMethod provided labelMap [constructorTagMethod]
      (constructorTagMethod { fmCode = replaceOp infoTagOp
        (FPutField "ghcjvm.rts.Info" "tag" "I") constructorTagCode })))
  bad "unlisted class refuses" (code [FNew "java.lang.Object", FReturn])
  bad "non-init invokespecial refuses"
    (code [FInvokeSpecial "ghcjvm.rts.Con$W1" "run" "(I)V", FReturn])
  bad "unlisted static refuses"
    (code [FInvokeStatic "ghcjvm.rts.Alloc" "otherCall" "(Lghcjvm/rts/Fiber;J)V", FReturn])
  bad "unlisted virtual refuses"
    (code [FInvokeVirtual "ghcjvm.rts.Fiber" "other" "(Lghcjvm/rts/Info;)V", FReturn])
  bad "duplicate info index refuses" (\m -> m { fmInfos = [thunkInfo, thunkInfo] })
  assert "label disagreement refuses"
    (isLeft (validateFinishedMethod provided [(vIdent, 1)] [sampleMethod] sampleMethod))

applicationCarrierControls :: IO ()
applicationCarrierControls = do
  let (provided, labelMap) = pools
      valid code locals = let m = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [m] m == Right ()
      refused code locals = let m = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in isLeft (validateFinishedMethod provided labelMap [m] m)
      applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      applyWord = FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
      applyVoid = FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      statusCode call = [FLoadRef 1, FLoadRef 0, FLoadRef 0, call, FIReturn]
      reserve = [ FLoadRef 1, FLdcInt 0, FLdcInt 1
                , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FPop ]
      reserveFailure = [ FLoadRef 1
                       , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
                       , FIReturn ]
      pushRCode = reserve ++
        [ FLoadRef 1, FLoadRef 0
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
        ] ++ reserveFailure
      applyFrameCode = reserve ++
        [ FLoadRef 1
        , FInvokeStatic "ghcjvm.rts.ApplyFrame" "voidFrame" "()Lghcjvm/rts/Info;"
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
        ] ++ reserveFailure
      takeRCode index slot =
        [ FLoadRef 1, FLdcInt index
        , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
        , FStoreRef slot, FLdcInt 0, FIReturn
        ]
  assert "Apply.applyRef status may return immediately" (valid (statusCode applyRef) 2)
  assert "Apply.applyWord status may return immediately" (valid (statusCode applyWord) 2)
  assert "Apply.applyVoid status may return immediately" (valid [FLoadRef 1, FLoadRef 0, applyVoid, FIReturn] 2)
  assert "overwritten Apply status refuses"
    (refused [FLoadRef 1, FLoadRef 0, applyVoid, FPop, FIReturn] 2)
  assert "Apply status with an intervening store refuses"
    (refused [FLoadRef 1, FLoadRef 0, applyVoid, FStoreInt 2, FIReturn] 3)
  assert "wrong Apply owner refuses"
    (refused [FLoadRef 1, FLoadRef 0,
      FInvokeStatic "ghcjvm.rts.Pap" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I",
      FIReturn] 2)
  assert "wrong Apply descriptor refuses"
    (refused [FLoadRef 1, FLoadRef 0,
      FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J",
      FPop2, FLdcInt 0, FIReturn] 2)
  assert "pushR in reserved application frame validates" (valid pushRCode 2)
  assert "pushR without reserve refuses"
    (refused [FLoadRef 1, FLoadRef 0,
      FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V",
      FLdcInt 0, FIReturn] 2)
  assert "pushR with a pop still requires reserve"
    (refused [FLoadRef 1, FLoadRef 0,
      FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V",
      FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;",
      FPop, FLdcInt 0, FIReturn] 2)
  assert "ApplyFrame exact reserved pushInfo window validates" (valid applyFrameCode 2)
  assert "reservation must precede existing word push in an apply method"
    (refused ([FLoadRef 1, FLdcLong 4,
      FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V"]
      ++ applyFrameCode) 2)
  assert "ApplyFrame without Fiber receiver refuses"
    (refused (reserve ++ [FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;",
      FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"] ++ reserveFailure) 2)
  assert "ApplyFrame value cannot escape pushInfo window"
    (refused (reserve ++ [FLoadRef 1,
      FInvokeStatic "ghcjvm.rts.ApplyFrame" "word" "()Lghcjvm/rts/Info;",
      FPop] ++ reserveFailure) 2)
  assert "wrong ApplyFrame descriptor refuses"
    (refused (reserve ++ [FLoadRef 1,
      FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Ljava/lang/Object;",
      FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"] ++ reserveFailure) 2)
  assert "takeR index zero validates" (valid (takeRCode 0 2) 3)
  assert "takeR final register validates" (valid (takeRCode 63 2) 3)
  assert "takeR index 64 refuses" (refused (takeRCode 64 2) 3)
  assert "takeR negative index refuses" (refused (takeRCode (-1) 2) 3)
  assert "takeR requires reference local store" (refused (takeRCode 0 2) 2)
  assert "takeR cannot store over receiver or Fiber locals" (refused (takeRCode 0 1) 3)

r2ReadWindows :: IO ()
r2ReadWindows = do
  let (provided, labelMap) = pools
      r2 = "ghcjvm.rts.Con$R2"
      bank index =
        [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        , FLdcInt index, FArrayLoad, FCheckCast r2
        ]
      extraction index field slot =
        bank index ++ [FGetField r2 field "Ljava/lang/Object;", FStoreRef slot]
      valid code locals =
        let method = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [method] method == Right ()
      refused code locals =
        let method = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in isLeft (validateFinishedMethod provided labelMap [method] method)
      finish = [FLdcInt 0, FIReturn]
  assert "R2 r0 at register 0 validates"
    (valid (extraction 0 "r0" 2 ++ finish) 3)
  assert "R2 r1 at final register 63 validates"
    (valid (extraction 63 "r1" 2 ++ finish) 3)
  assert "R2 register 64 refuses" (refused (extraction 64 "r0" 2 ++ finish) 3)
  assert "R2 negative register refuses" (refused (extraction (-1) "r0" 2 ++ finish) 3)
  assert "R2 extraction requires the Fiber receiver"
    (refused (FLoadRef 0 : drop 1 (extraction 0 "r0" 2) ++ finish) 3)
  assert "R2 extraction requires its bounded local store"
    (refused (extraction 0 "r0" 3 ++ finish) 3)
  assert "R2 extraction cannot store to Fiber local"
    (refused (extraction 0 "r0" 1 ++ finish) 3)
  assert "R2 extraction accepts only r0 or r1"
    (refused (extraction 0 "r2" 2 ++ finish) 3)
  assert "R2 field read must immediately follow its cast and store"
    (refused (bank 0 ++ [FGetField r2 "r0" "Ljava/lang/Object;", FPop] ++ finish) 3)
  assert "R2 cast cannot read a non-Fiber reference array"
    (refused ([FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0,
      FArrayLoad, FCheckCast r2, FGetField r2 "r0" "Ljava/lang/Object;",
      FStoreRef 2] ++ finish) 3)
  assert "R2 does not admit arbitrary constructor subclasses"
    (refused ([FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
      FLdcInt 0, FArrayLoad, FCheckCast "ghcjvm.rts.ConN",
      FGetField "ghcjvm.rts.ConN" "r0" "Ljava/lang/Object;", FStoreRef 2] ++ finish) 3)

w1ReadWindows :: IO ()
w1ReadWindows = do
  let (provided, labelMap) = pools
      w1 = "ghcjvm.rts.Con$W1"
      bank index = [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
                    FLdcInt index, FArrayLoad]
      readWord index slot = bank index ++ [FCheckCast w1, FGetField w1 "w0" "J", FStoreWord slot]
      finish = [FLdcInt 0, FIReturn]
      valid code locals = let method = sampleMethod {fmCode=code ++ finish, fmMaxLocals=locals}
                         in validateFinishedMethod provided labelMap [method] method == Right ()
      refused code locals = not (valid code locals)
  assert "W1 first REF register and two-slot local validate" (valid (readWord 0 2) 4)
  assert "W1 last REF register validates" (valid (readWord 63 2) 4)
  assert "W1 higher two-slot local validates" (valid (readWord 0 5) 7)
  assert "W1 negative REF register refuses" (refused (readWord (-1) 2) 4)
  assert "W1 REF register beyond bank refuses" (refused (readWord 64 2) 4)
  assert "W1 long needs its second local slot" (refused (readWord 0 2) 3)
  assert "W1 cannot overwrite receiver or Fiber" (refused (readWord 0 1) 4)
  assert "W1 cannot read arbitrary object reference"
    (refused [FLoadRef 0,FCheckCast w1,FGetField w1 "w0" "J",FStoreWord 2] 4)
  assert "W1 field requires its exact cast"
    (refused (bank 0 ++ [FGetField w1 "w0" "J",FStoreWord 2]) 4)
  assert "W1 cast cannot escape its read window" (refused (bank 0 ++ [FCheckCast w1,FPop]) 4)
  assert "W1 word cannot escape without a word-local store"
    (refused (bank 0 ++ [FCheckCast w1,FGetField w1 "w0" "J",FPop2]) 4)
  assert "W1 cannot use a reference store for its word"
    (refused (bank 0 ++ [FCheckCast w1,FGetField w1 "w0" "J",FStoreRef 2]) 4)
  assert "W1 cannot read another field"
    (refused (bank 0 ++ [FCheckCast w1,FGetField w1 "w1" "J",FStoreWord 2]) 4)
  assert "W1 cannot use a non-word payload descriptor"
    (refused (bank 0 ++ [FCheckCast w1,FGetField w1 "w0" "I",FStoreWord 2]) 4)
  assert "W1 cannot use a non-reference bank descriptor"
    (refused ([FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "w" "[J",FLdcInt 0,FArrayLoad,
      FCheckCast w1,FGetField w1 "w0" "J",FStoreWord 2]) 4)
  assert "W1 read window cannot be split by a branch label"
    (refused (bank 0 ++ [FCheckCast w1,FLabel "split",FGetField w1 "w0" "J",FStoreWord 2]) 4)
  assert "W1 cannot write its immutable payload"
    (refused (bank 0 ++ [FCheckCast w1,FLdcLong 3,FPutField w1 "w0" "J"]) 4)

savedRefPopWindows :: IO ()
savedRefPopWindows = do
  let (provided, labelMap) = pools
      popR = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      reserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
      stableReserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      reserveFailed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      savedInfo = resumeInfo { miIncomingW = 0, miIncomingR = 1, miSavedR = 1 }
      legacyDiscardInfo = thunkInfo { miSavedR = 2 }
      legacyDiscardCode = [FLoadRef 1, popR, FPop, FLdcInt 0, FIReturn]
      prefix = [ FLoadRef 1, FLdcInt 1, FLdcInt 0, stableReserve, FIfNe "resume"
               , FLoadRef 1, reserveFailed, FIReturn, FLabel "resume"
               , FLoadRef 1, popR, FPop
               ]
      payload local root =
        [ FLoadRef 1, popR, FStoreRef local
        , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        , FLdcInt root, FLoadRef local, FArrayStore
        ]
      valid code locals =
        let method = sampleMethod
              { fmInfos = [savedInfo], fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [method] method == Right ()
      validWithInfo info code locals =
        let method = sampleMethod
              { fmInfos = [info], fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [method] method == Right ()
      refused code locals =
        let method = sampleMethod
              { fmInfos = [savedInfo], fmCode = code, fmMaxLocals = locals }
        in isLeft (validateFinishedMethod provided labelMap [method] method)
      legacyValid info =
        let method = sampleMethod { fmInfos = [info], fmCode = legacyDiscardCode }
        in validateFinishedMethod provided labelMap [method] method == Right ()
  assert "legacy THUNK saved captures retain discard-only popR behavior"
    (legacyValid legacyDiscardInfo)
  assert "legacy RETURN_POINT saved refs retain discard-only popR behavior"
    (legacyValid savedInfo)
  assert "one saved REF pops after stable reserve and restores Fiber.r[0]"
    (valid (prefix ++ payload 2 0 ++ [FLdcInt 0, FIReturn]) 3)
  let voidInfo = savedInfo { miIncomingR = 0 }
      pushedPayload = [FLoadRef 1, popR, FStoreRef 2, FLoadRef 1, FLoadRef 2,
        FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"]
  assert "VOID resume immediately restores its saved REF to the bank"
    (validWithInfo voidInfo (prefix ++ payload 2 0 ++ [FLdcInt 0, FIReturn]) 3)
  assert "VOID resume immediately pushes its saved REF back on the fiber stack"
    (validWithInfo voidInfo (prefix ++ pushedPayload ++ [FLdcInt 0, FIReturn]) 3)
  assert "VOID saved REF refuses a delayed restore"
    (not (validWithInfo voidInfo
      (prefix ++ [FLoadRef 1, popR, FStoreRef 2, FLdcInt 0, FPop]
        ++ [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
            FLdcInt 0, FLoadRef 2, FArrayStore, FLdcInt 0, FIReturn]) 3))
  assert "VOID saved REF refuses an incoming word disguised as no incoming REF"
    (not (validWithInfo (voidInfo { miIncomingW = 1 })
      (prefix ++ payload 2 0 ++ [FLdcInt 0, FIReturn]) 3))
  let applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      applyTail =
        [ FLoadRef 1, FLoadRef 2
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
        , FLoadRef 1
        , FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
        , FLoadRef 1, FLoadRef 0, FLoadRef 0, applyRef, FIReturn
        ]
      applyFrameTail =
        [ FLoadRef 1
        , FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
        , FLoadRef 1, FLoadRef 0, FLoadRef 0, applyRef, FIReturn
        ]
  assert "stable saved REF resume may push an ApplyFrame after restoring its root"
    (valid (prefix ++ payload 2 0 ++ applyTail) 3)
  assert "stable resume without saved REF may push an ApplyFrame"
    (validWithInfo (savedInfo { miSavedR = 0 }) (prefix ++ applyFrameTail) 2)
  assert "straight-line saved REF pop needs no reserve"
    (valid ([FLoadRef 1, popR, FPop] ++ payload 2 0 ++ [FLdcInt 0, FIReturn]) 3)
  assert "new saved REF pop refuses spill-capable ordinary reserve"
    (refused (replaceOp stableReserve reserve prefix ++ payload 2 0
      ++ [FLdcInt 0, FIReturn]) 3)
  assert "stable reserve cannot follow the saved REF pop"
    (refused ([FLoadRef 1, popR, FPop] ++ payload 2 0
      ++ [FLoadRef 1, FLdcInt 1, FLdcInt 0, stableReserve, FIfNe "late-reserve"
         , FLoadRef 1, reserveFailed, FIReturn, FLabel "late-reserve"
         , FLdcInt 0, FIReturn]) 3)
  assert "saved REF local is bounded"
    (refused (prefix ++ payload 3 0 ++ [FLdcInt 0, FIReturn]) 3)
  assert "saved REF must restore to incoming Fiber.r[0]"
    (refused (prefix ++ payload 2 1 ++ [FLdcInt 0, FIReturn]) 3)
  assert "saved REF pop cannot precede its reserve"
    (refused ([FLoadRef 1, popR, FPop] ++ payload 2 0
      ++ [FLoadRef 1, FLdcInt 0, FLdcInt 1, reserve, FPop,
          FLoadRef 1, reserveFailed, FIReturn]) 3)
  assert "saved REF reserve keeps the immediate untouched failure return"
    (refused (replaceOp FIReturn FPop prefix ++ payload 2 0
      ++ [FLdcInt 0, FIReturn]) 3)
  assert "saved REF pop requires the own Info discard"
    (refused ([FLoadRef 1, popR, FStoreRef 2] ++ payload 2 0
      ++ [FLdcInt 0, FIReturn]) 3)
  assert "saved REF pop count agrees with saved_r"
    (let twoSaved = savedInfo { miSavedR = 2 }
         method = sampleMethod { fmInfos = [twoSaved], fmCode = prefix ++ payload 2 0 ++ [FLdcInt 0, FIReturn], fmMaxLocals = 3 }
     in isLeft (validateFinishedMethod provided labelMap [method] method))
  assert "saved REF lane refuses saved words"
    (let wordsSaved = savedInfo { miSavedW = 1 }
         method = sampleMethod { fmInfos = [wordsSaved], fmCode = prefix ++ payload 2 0 ++ [FLdcInt 0, FIReturn], fmMaxLocals = 3 }
     in isLeft (validateFinishedMethod provided labelMap [method] method))
  assert "new saved REF store window refuses the wrong info kind"
    (let wrongKind = savedInfo { miKind = Thunk }
         method = sampleMethod { fmInfos = [wrongKind], fmCode = prefix ++ payload 2 0 ++ [FLdcInt 0, FIReturn], fmMaxLocals = 3 }
     in isLeft (validateFinishedMethod provided labelMap [method] method))

-- | Source-bound scheduling-spine resume: the declared incoming
-- bindings stage out of bank slot zero before the info pop, then the
-- info pop and exactly the scope-declared LIFO payload pops. Payload
-- values stay in their source locals: no bank republish is forced.
-- Each refusal flips exactly one window rule (bind presence, order,
-- count, local, slot, reserve, scope ambiguity); the legacy one-REF
-- windows stay untouched for methods without a spine scope.
spinePopWindows :: IO ()
spinePopWindows = do
  let (provided, labelMap) = pools
      ctx = "method(hs/u/M.b0)"
      popR = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      stableReserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      reserveFailed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      r1 = "ghcjvm.rts.Con$R1"
      spineInfo = resumeInfo { miIncomingW = 0, miIncomingR = 1, miSavedR = 2 }
      scopeTwo = SpineMethodScope vIdent spineInfo 2 [2, 3, 4] [2, 3] [SpineRef 4]
      scopeZero = SpineMethodScope vIdent (spineInfo { miSavedR = 0 }) 0 [2] [] [SpineRef 2]
      sparseInfo = spineInfo { miSavedR = 1 }
      scopeSparse = SpineMethodScope vIdent sparseInfo 1 [6, 7] [6] [SpineRef 7]
      scopeSparseTwo = SpineMethodScope vIdent spineInfo 2 [6, 7, 8] [6, 8] [SpineRef 7]
      voidInfo = resumeInfo { miIncomingW = 0, miIncomingR = 0, miSavedR = 1 }
      scopeVoid = SpineMethodScope vIdent voidInfo 1 [3] [3] []
      scopeDead = SpineMethodScope vIdent sparseInfo 1 [8] [8] []
      scopeMVar = SpineMethodScope vIdent sparseInfo 1 [5, 8] [8] [SpineMVar 5]
      mvarBind slot =
        [ FLoadRef 1, rBank, FLdcInt 0, FArrayLoad
        , FCheckCast r1, FGetField r1 "r0" "Ljava/lang/Object;", FStoreRef slot ]
      bind incoming =
        [ FLoadRef 1, rBank, FLdcInt 0, FArrayLoad, FStoreRef incoming ]
      infoPop = [ FLoadRef 1, popR, FPop ]
      pay local = [ FLoadRef 1, popR, FStoreRef local ]
      restore slot local =
        [ FLoadRef 1, rBank, FLdcInt slot, FLoadRef local, FArrayStore ]
      reservePrefix =
        [ FLoadRef 1, FLdcInt 1, FLdcInt 0, stableReserve, FIfNe "resume"
        , FLoadRef 1, reserveFailed, FIReturn, FLabel "resume"
        ]
      insertedCall =
        [ FLoadRef 1
        , FInvokeStatic "ghcjvm.rts.ApplyFrame" "voidFrame" "()Lghcjvm/rts/Info;"
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
        ]
      body = [FLdcInt 0, FIReturn]
      prologueTwo incoming =
        bind incoming ++ infoPop ++ pay 2 ++ pay 3
          ++ restore 0 2 ++ restore 1 3 ++ body
      run scope code locals =
        let method = sampleMethod
              { fmInfos = [smsInfo scope], fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethodWithSpineScopes [scope] [] [] provided labelMap [method] method
      runAll scopes code locals =
        let method = sampleMethod
              { fmInfos = [spineInfo], fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethodWithSpineScopes scopes [] [] provided labelMap [method] method
      valid scope code locals = run scope code locals == Right ()
      refused scope code locals = isLeft (run scope code locals)
  assert "spine resume binds incoming before two payload pops and restores the bank"
    (valid scopeTwo (reservePrefix ++ prologueTwo 4) 5)
  assert "spine resume without a reserve keeps the straight-line prologue"
    (valid scopeTwo (prologueTwo 4) 5)
  assert "spine resume with no saved payloads still binds incoming first"
    (valid scopeZero (bind 2 ++ infoPop ++ body) 3)
  assert "spine resume with a leading entry label keeps the exact prologue"
    (valid scopeTwo ([FLabel "b0"] ++ reservePrefix ++ prologueTwo 4) 5)
  assert "spine resume with a leading label and no reserve binds adjacent"
    (valid scopeTwo ([FLabel "b0"] ++ prologueTwo 4) 5)
  assert "spine resume without the incoming bind refuses"
    (refused scopeTwo (infoPop ++ pay 2 ++ pay 3 ++ restore 0 2 ++ restore 1 3 ++ body) 5)
  assert "spine resume with one payload short of the scope refuses"
    (refused scopeTwo (bind 4 ++ infoPop ++ pay 2 ++ restore 0 2 ++ body) 5)
  assert "spine resume with the bind after the pops refuses the prologue bind"
    (run scopeTwo (reservePrefix ++ infoPop ++ pay 2 ++ pay 3 ++ bind 4
      ++ restore 0 2 ++ restore 1 3 ++ body) 5
      == Left ("scheduling spine resume does not bind the incoming result once at " ++ ctx))
  assert "spine resume with a call between bind and info pop refuses adjacency"
    (run scopeTwo (reservePrefix ++ bind 4 ++ insertedCall ++ infoPop ++ pay 2 ++ pay 3
      ++ restore 0 2 ++ restore 1 3 ++ body) 5
      == Left ("scheduling spine incoming bind is not adjacent to the info pop at " ++ ctx))
  assert "spine resume with incoming in a payload local refuses"
    (run scopeTwo (bind 2 ++ infoPop ++ pay 2 ++ pay 3 ++ restore 0 2 ++ restore 1 3 ++ body) 5
      == Left ("scheduling spine incoming result is not in a safe live local at " ++ ctx))
  assert "spine resume with swapped payload locals refuses the dense window"
    (refused scopeTwo (bind 4 ++ infoPop ++ pay 3 ++ pay 2 ++ restore 0 2 ++ restore 1 3 ++ body) 5)
  assert "spine resume with a payload popped to the wrong local refuses"
    (refused scopeTwo (bind 4 ++ infoPop ++ pay 2 ++ pay 4 ++ body) 5)
  assert "spine resume needs no bank republish after its payload pops"
    (valid scopeTwo (bind 4 ++ infoPop ++ pay 2 ++ pay 3 ++ body) 5)
  assert "spine resume with a sparse single payload local validates"
    (valid scopeSparse (bind 7 ++ infoPop ++ pay 6 ++ body) 8)
  assert "spine resume with sparse payload locals validates"
    (valid scopeSparseTwo (bind 7 ++ infoPop ++ pay 6 ++ pay 8 ++ body) 9)
  assert "spine resume with no incoming lanes binds nothing"
    (valid scopeVoid (infoPop ++ pay 3 ++ body) 4)
  assert "spine resume with a dead incoming lane binds nothing"
    (valid scopeDead (infoPop ++ pay 8 ++ body) 9)
  assert ("spine resume may project its incoming lane through Con$R1: " ++ show (run scopeMVar (mvarBind 5 ++ infoPop ++ pay 8 ++ body) 9))
    (valid scopeMVar (mvarBind 5 ++ infoPop ++ pay 8 ++ body) 9)
  assert "spine resume with a forged projection field refuses"
    (refused scopeMVar
      ([FLoadRef 1, rBank, FLdcInt 0, FArrayLoad
       , FCheckCast r1, FGetField r1 "r1" "Ljava/lang/Object;", FStoreRef 5]
        ++ infoPop ++ pay 8 ++ body) 9)
  assert "spine resume with an extra pop beyond the scope refuses"
    (refused scopeTwo (bind 4 ++ infoPop ++ pay 2 ++ pay 3 ++ pay 4 ++ restore 0 2 ++ restore 1 3 ++ body) 5)
  assert "duplicate spine scopes refuse explicitly"
    (runAll [scopeTwo, scopeTwo] (prologueTwo 4) 5
      == Left ("duplicate scheduling spine scope at " ++ ctx))
  assert "duplicate spine scopes with differing vectors refuse explicitly"
    (runAll [scopeTwo, scopeTwo { smsSavedLocals = [2, 4], smsLiveLocals = [2, 3, 4] }] (prologueTwo 4) 5
      == Left ("duplicate scheduling spine scope at " ++ ctx))
  assert "ambiguous spine scopes across infos refuse explicitly"
    (let otherInfo = spineInfo { miIndex = 9, miName = "s9" }
         scopeOther = SpineMethodScope vIdent otherInfo 0 [2] [] [SpineRef 2]
         method = sampleMethod
           { fmInfos = [spineInfo, otherInfo], fmCode = prologueTwo 4, fmMaxLocals = 5 }
     in validateFinishedMethodWithSpineScopes [scopeTwo, scopeOther] [] [] provided labelMap [method] method
       == Left ("ambiguous spine scope at " ++ ctx))

-- | Declared spine scopes encode through the existing @PJson@ carrier
-- in the finished-method key style: profile tag, full canonical
-- binding, exact canonical info, ordered LIFO payload locals and
-- ordered incoming bindings.
spineScopeEncoding :: IO ()
spineScopeEncoding = do
  let info = resumeInfo { miIncomingW = 0, miIncomingR = 1, miSavedR = 1 }
      scope = SpineMethodScope vIdent info 1 [6, 7] [6] [SpineRef 7]
      text = renderJson (encodeSpineMethodScope scope)
  assert "scope profile tag" ("\"profile\":\"mplan-spine-scope-v1\"" `isInfixOf` text)
  assert "scope profile tag matches the exported constant"
    (("\"profile\":\"" ++ spineScopeProfile ++ "\"") `isInfixOf` text)
  assert "scope saved vector" ("\"saved_r_locals\":[6]" `isInfixOf` text)
  assert "scope incoming vector"
    ("\"incoming_bindings\":[{\"kind\":\"ref\",\"slot\":7}]" `isInfixOf` text)
  assert "scope info is canonical" ("\"saved_r\":1" `isInfixOf` text)

-- | MVar/fork scheduling admission against the Root-corrected
-- transfer contract (the original helper's @CONTINUE@-0 publishes are
-- unqualified, not normative): pure publishes return @RETURN@, blocking
-- transfers install their exact resume frame in @Fiber.next@ before the
-- call and convert @CONTINUE@ to @RETURN@ while returning @BLOCK@
-- untouched. Each refusal flips exactly one window rule (receiver,
-- resume, descriptor, bank, local, constructor shape, order, status
-- use), and unlisted MVar/ForkOps entries keep refusing. Methods carry
-- no saved-pop frame: complete scheduling still waits for the
-- Root-owned resume seam, and frame validation is not weakened to
-- manufacture that pass.
mvarForkAdmission :: IO ()
mvarForkAdmission = do
  let (provided, labelMap) = pools
      mvar = "ghcjvm.rts.MVar"
      r1 = "ghcjvm.rts.Con$R1"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      nextPut = FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      putFrame = FInvokeStatic "ghcjvm.rts.MVarPutResume" "frame" "()Lghcjvm/rts/Info;"
      takeFrame = FInvokeStatic "ghcjvm.rts.ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      putCall = FInvokeVirtual mvar "put" "(Lghcjvm/rts/Fiber;)I"
      takeCall = FInvokeVirtual mvar "take" "(Lghcjvm/rts/Fiber;)I"
      forkCall = FInvokeStatic "ghcjvm.rts.ForkOps" "fork"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;"
      convert label =
        [ FDup, FIfEq label, FIReturn, FLabel label, FPop, FLdcInt 2, FIReturn ]
      install frame = [ FLoadRef 1, frame, nextPut ]
      valid code locals =
        let method = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [method] method == Right ()
      refused code locals = not (valid code locals)
      alloc =
        [ FNew mvar, FDup
        , FInvokeSpecial mvar "<init>" "()V"
        , FStoreRef 2
        , FLoadRef 1, rBank, FLdcInt 0
        , FLoadRef 2, FArrayStore
        , FLdcInt 2, FIReturn
        ]
      field =
        [ FLoadRef 1, rBank, FLdcInt 0
        , FLoadRef 2, FArrayStore
        , FLoadRef 1, rBank, FLdcInt 0
        , FArrayLoad
        , FCheckCast r1
        , FGetField r1 "r0" "Ljava/lang/Object;"
        , FStoreRef 3
        , FLoadRef 1, rBank, FLdcInt 0
        , FLoadRef 3, FArrayStore
        , FLdcInt 2, FIReturn
        ]
      put = install putFrame
        ++ [ FLoadRef 1, rBank, FLdcInt 0
           , FLoadRef 2, FArrayStore
           , FLoadRef 1, rBank, FLdcInt 1
           , FLoadRef 3, FArrayStore
           , FLoadRef 2
           , FCheckCast mvar, FLoadRef 1
           , putCall
           ]
        ++ convert "ok"
      takeM = install takeFrame
        ++ [ FLoadRef 2
           , FCheckCast mvar, FLoadRef 1
           , takeCall
           ]
        ++ convert "ok"
      clearedTake =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "go"
        , FLoadRef 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        , FIReturn, FLabel "go"
        , FLoadRef 1, FLoadRef 2
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
        , FLoadRef 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V"
        ]
        ++ takeM
      stalePut =
        [ FLoadRef 1, rBank, FLdcInt 0
        , FLoadRef 2, FArrayStore
        , FLoadRef 1, rBank, FLdcInt 1
        , FLoadRef 3, FArrayStore
        , FLoadRef 2
        , FCheckCast mvar, FLoadRef 1
        , putCall, FIReturn
        ]
      staleTake =
        [ FLoadRef 2
        , FCheckCast mvar, FLoadRef 1
        , takeCall, FIReturn
        ]
      fork =
        [ FLoadRef 1, FLoadRef 2
        , forkCall
        , FStoreRef 3
        , FLoadRef 1, rBank, FLdcInt 0
        , FLoadRef 3, FArrayStore
        , FLdcInt 2, FIReturn
        ]
      prefixedPut =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "go"
        , FLoadRef 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        , FIReturn, FLabel "go"
        , FLoadRef 1
        , FInvokeStatic "ghcjvm.rts.ApplyFrame" "voidFrame" "()Lghcjvm/rts/Info;"
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
        ] ++ put
  assert "MVar allocation window validates" (valid alloc 3)
  assert "R1 single-reference enter window validates" (valid field 4)
  assert "R1 enter at final register validates"
    (valid (replaceAt 2 (FLdcInt 63) (replaceAt 7 (FLdcInt 63) field)) 4)
  assert "MVar put resume-stage-convert window validates" (valid put 4)
  assert "MVar take resume-convert window validates" (valid takeM 3)
  assert "take transfer may clear the result bank after pushes before install"
    (valid clearedTake 3)
  assert "fork spawn window validates" (valid fork 4)
  assert "put coexists with caller reserve and resume push" (valid prefixedPut 4)
  assert "stale CONTINUE allocation publish refuses"
    (refused (replaceAt 9 (FLdcInt 0) alloc) 3)
  assert "stale CONTINUE enter publish refuses"
    (refused (replaceAt 17 (FLdcInt 0) field) 4)
  assert "stale CONTINUE fork publish refuses"
    (refused (replaceAt 9 (FLdcInt 0) fork) 4)
  assert "stale unconverted put status refuses" (refused stalePut 4)
  assert "stale unconverted take status refuses" (refused staleTake 3)
  assert "put with unconverted status refuses"
    (refused (take 17 put ++ [FIReturn]) 4)
  assert "take with unconverted status refuses"
    (refused (take 7 takeM ++ [FIReturn]) 3)
  assert "put with rewritten terminal refuses"
    (refused (replaceAt 22 (FLdcInt 1) put) 4)
  assert "take with stale terminal refuses"
    (refused (replaceAt 12 (FLdcInt 0) takeM) 3)
  assert "put without its blocking resume refuses"
    (refused (drop 3 put) 4)
  assert "take without its blocking resume refuses"
    (refused (drop 3 takeM) 3)
  assert "put with the take resume refuses"
    (refused (replaceAt 1 takeFrame put) 4)
  assert "take with the put resume refuses"
    (refused (replaceAt 1 putFrame takeM) 3)
  assert "put with late resume install refuses"
    (refused (take 13 put ++ install putFrame ++ drop 13 put) 4)
  assert "put with a fiber write after the call refuses"
    (refused (take 17 put
      ++ [FLoadRef 1, rBank, FLdcInt 0, FLoadRef 2, FArrayStore]
      ++ drop 17 put) 4)
  assert "put with wrong Fiber receiver refuses"
    (refused (replaceAt 15 (FLoadRef 0) put) 4)
  assert "take with forged status descriptor refuses"
    (refused (replaceAt 6 (FInvokeVirtual mvar "take" "(Lghcjvm/rts/Fiber;)J") takeM) 3)
  assert "put with unbounded bank index refuses"
    (refused (replaceAt 5 (FLdcInt 64) put) 4)
  assert "put cannot overwrite the Fiber local"
    (refused (replaceAt 13 (FLoadRef 1) put) 4)
  assert "take with wrong constructor cast refuses"
    (refused (replaceAt 4 (FCheckCast "ghcjvm.rts.Con$R2") takeM) 3)
  assert "R1 enter with wrong bank receiver refuses"
    (refused (replaceAt 5 (FLoadRef 0) field) 4)
  assert "R1 enter without its local store refuses"
    (refused (replaceAt 11 FPop field) 4)
  assert "R1 enter with unbounded bank index refuses"
    (refused (replaceAt 7 (FLdcInt 64) field) 4)
  assert "R1 admits only the r0 field"
    (refused (replaceAt 10 (FGetField r1 "r1" "Ljava/lang/Object;") field) 4)
  assert "R1 enter must publish its unwrapped local"
    (refused (take 12 field ++ drop 17 field) 4)
  assert "R1 enter publishes the unwrapped local, not another"
    (refused (replaceAt 15 (FLoadRef 2) field) 4)
  assert "R1 enter stages a bounded reference local"
    (refused (replaceAt 3 (FLoadRef 1) field) 4)
  assert "R1 enter reloads its staged register"
    (refused (replaceAt 7 (FLdcInt 1) field) 4)
  assert "R1 enter stages its reloaded register"
    (refused (replaceAt 2 (FLdcInt 1) field) 4)
  assert "MVar allocation without dup refuses"
    (refused (take 1 alloc ++ drop 2 alloc) 3)
  assert "MVar allocation with forged init descriptor refuses"
    (refused (replaceAt 2 (FInvokeSpecial mvar "<init>" "(I)V") alloc) 3)
  assert "MVar allocation cannot overwrite the Fiber local"
    (refused (replaceAt 3 (FStoreRef 1) alloc) 3)
  assert "MVar allocation must publish its stored local"
    (valid alloc 3 && refused (replaceAt 7 (FLoadRef 3) alloc) 4)
  assert "fork with wrong Fiber receiver refuses"
    (refused (replaceAt 0 (FLoadRef 0) fork) 4)
  assert "fork with forged handle descriptor refuses"
    (refused (replaceAt 2 (FInvokeStatic "ghcjvm.rts.ForkOps" "fork"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;") fork) 4)
  assert "fork cannot overwrite the Fiber local"
    (refused (replaceAt 3 (FStoreRef 1) fork) 4)
  assert "MVar cast outside a transfer window refuses"
    (refused [FLoadRef 2, FCheckCast mvar, FPop, FLdcInt 0, FIReturn] 3)
  assert "arbitrary Fiber.next write in a transfer method refuses"
    (refused (take 3 put
      ++ [FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 0
         , FArrayLoad, nextPut]
      ++ drop 3 put) 4)
  assert "unlisted MVar read refuses"
    (refused [FLoadRef 2, FCheckCast mvar, FLoadRef 1,
      FInvokeVirtual mvar "read" "(Lghcjvm/rts/Fiber;)I", FIReturn] 3)
  assert "unlisted forkOn refuses"
    (refused [FLoadRef 1, FLdcLong 0, FLoadRef 2,
      FInvokeStatic "ghcjvm.rts.ForkOps" "forkOn"
        "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/ThreadId;",
      FStoreRef 3, FLdcInt 0, FIReturn] 4)

-- | Catch# handler-install admission: the compiled-handler install
-- reads the CURRENT mask (never a constant) and installs through the
-- exact pushCompiled triple with the untouched reserve-failure
-- return. The install carries no pushes, so no reserve is required.
catchPushAdmission :: IO ()
catchPushAdmission = do
  let (provided, labelMap) = pools
      install =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "go"
        , FLoadRef 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        , FIReturn, FLabel "go"
        , FLoadRef 1
        , FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 7, FArrayLoad
        , FLoadRef 2
        , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "mask" "I"
        , FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled"
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"
        , FIfNe "catchOk", FLoadRef 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        , FIReturn, FLabel "catchOk"
        , FLdcInt 2, FIReturn
        ]
      run code locals =
        let method = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [method] method
  assert "catch handler install validates"
    (run install 4 == Right ())
  assert "catch install with a forged descriptor refuses"
    (isLeft (run (replaceAt 18 (FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled"
      "(Lghcjvm/rts/Fiber;)Z") install) 4))
  assert "catch install with a constant mask refuses"
    (run (take 16 install ++ [FLdcInt 1] ++ drop 18 install) 4
      == Left ("catch pushCompiled install is outside its exact window at method(hs/u/M.b0)"))
  assert "catch install with a wrong receiver refuses"
    (isLeft (run (replaceAt 10 (FLoadRef 2) install) 4))
  assert "catch install with a rewritten failure return refuses"
    (isLeft (run (replaceAt 22 (FLdcInt 0) install) 4))
  assert "catch install with a written mask refuses"
    (isLeft (run (take 16 install ++ [FLoadRef 1, FPutField "ghcjvm.rts.Fiber" "mask" "I"] ++ drop 18 install) 4))

-- | Closed STM-family bool-push admission: the exact fiber plus Pap
-- operands, one frame-push static, the @IfNe@ success edge, the
-- untouched @reserveFailed@ failure return, and the success edge
-- re-entering the SAME first Pap action through
-- @Stm.enterNullaryAction@. Positive pins the direct-@catchRetry#@
-- shape field-for-field; the role-level rows pin the sibling triples
-- and every closed-window deviation (missing push, malformed branch,
-- altered re-entry operand, stray pushes, explicit reserve). No JVM
-- execution: these are structural facts about validation, not a run.
boolPushAdmission :: IO ()
boolPushAdmission = do
  let (provided, labelMap) = pools
      leftInfo = MethodInfo 3 Function "f3" 1 0 0 0 0 False
      rightInfo = MethodInfo 4 Function "f4" 1 0 0 0 0 False
      pap idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad
        , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
        ]
      retryPush = FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
      stmPush = FInvokeStatic "ghcjvm.rts.CatchStmFrame" "push"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
      atomicPush = FInvokeStatic "ghcjvm.rts.AtomicallyFrame" "push"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z"
      enterNullary = FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      failed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      install =
        [ FLabel "b0", FLoadRef 1 ] ++ pap 3 ++ pap 4 ++
        [ retryPush, FIfNe "b0ok", FLoadRef 1, failed
        , FIReturn, FLabel "b0ok", FLoadRef 1 ] ++ pap 3 ++
        [ enterNullary, FIReturn ]
      method = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [thunkInfo, leftInfo, rightInfo] install
      run code locals =
        let m = method { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [m] m
  assert "bool-push catchRetry# install validates"
    (run install 2 == Right ())
  assert "bool-push swapped re-entry refuses"
    (run (take 21 install ++ [FLdcInt 4] ++ drop 22 install) 2
      == Left ("bool frame push success edge does not re-enter the first frame operand at method(hs/u/M.b0)"))
  assert "bool-push stray prologue Pap refuses"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0"] ++ pap 5 ++ [FLoadRef 1] ++ pap 3 ++ pap 4 ++
       [ retryPush, FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1] ++ pap 3 ++
       [ enterNullary, FIReturn ] )
      == Left ("bool frame push carries a stray Pap window at ctx"))
  assert "bool-push altered entry triple refuses"
    (isLeft (run (take 24 install ++
      [FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"] ++
      drop 25 install) 2))
  assert "bool-push missing install refuses"
    (run (take 12 install ++ drop 13 install) 2
      == Left ("frame carrier without a reserve or pop role at method(hs/u/M.b0)"))
  assert "bool-push missing failure edge refuses before the legacy vacuous pass"
    (checkFrameDiscipline "ctx" (take 15 install ++ drop 16 install)
      == Left ("bool frame push lacks exactly one reserve_failed return at ctx"))
  assert "bool-push wrong receiver refuses"
    (checkFrameDiscipline "ctx" (take 1 install ++ [FLoadRef 2] ++ drop 2 install)
      == Left ("bool frame push prefix lacks the exact fiber receiver at ctx"))
  assert "bool-push truncated tail refuses"
    (checkFrameDiscipline "ctx" (take (length install - 1) install)
      == Left ("bool frame push success edge does not re-enter through enterNullaryAction at ctx"))
  assert "bool-push single-operand catchSTM# install refuses"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0", FLoadRef 1] ++ pap 3 ++
       [stmPush, FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1] ++ pap 3 ++
       [enterNullary, FIReturn] )
      == Left ("bool frame push operand is neither a Pap window nor a slot action at ctx"))
  assert "bool-push retargeted branch refuses"
    (isLeft (run (replaceAt 13 (FIfNe "b0") install) 2))
  assert "bool-push stray push effect refuses"
    (isLeft (run (take 25 install ++
      [FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"] ++
      drop 25 install) 2))
  assert "bool-push explicit reserve refuses"
    (isLeft (run ([FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1,
      FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "b0go",
      FLoadRef 1, failed, FIReturn, FLabel "b0go"] ++ drop 1 install) 2))
  assert "bool-push forged install descriptor refuses"
    (isLeft (run (replaceAt 12 (FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push"
      "(Lghcjvm/rts/Fiber;)Z") install) 2))
  assert "bool-push sat-style catchSTM# role validates"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0", FLoadRef 1, FLoadRef 6] ++ pap 3 ++
       [stmPush, FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1, FLoadRef 6] ++
       [enterNullary, FIReturn] )
      == Right ())
  assert "bool-push sat slot mismatch refuses"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0", FLoadRef 1, FLoadRef 6] ++ pap 3 ++
       [stmPush, FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1, FLoadRef 7] ++
       [enterNullary, FIReturn] )
      == Left ("bool frame push success edge does not re-enter the first frame operand at ctx"))
  assert "bool-push single-operand atomically# role validates"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0", FLoadRef 1] ++ pap 3 ++
       [atomicPush, FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1] ++ pap 3 ++
       [enterNullary, FIReturn] )
      == Right ())
  assert "bool-push two-operand atomically# install refuses at the receiver gate"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0", FLoadRef 1] ++ pap 3 ++ pap 4 ++
       [atomicPush, FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1] ++ pap 3 ++
       [enterNullary, FIReturn] )
      == Left ("bool frame push prefix lacks the exact fiber receiver at ctx"))
  assert "bool-push normal CatchFrame geometry never takes this role"
    (checkFrameDiscipline "ctx"
      ([FLabel "b0", FLoadRef 1] ++ pap 3 ++
       [FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled"
          "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z",
        FIfNe "b0ok", FLoadRef 1, failed
       , FIReturn, FLabel "b0ok", FLoadRef 1] ++ pap 3 ++
       [enterNullary, FIReturn] )
      == Left ("frame carrier without a reserve or pop role at ctx"))

-- | Single textual substitution; the test inputs are fixed strings,
-- so a missing needle is a test bug, not a refusal case.
swap :: String -> String -> String -> String
swap _ _ [] = []
swap needle replacement hay@(c : cs)
  | needle `isPrefixOf` hay = replacement ++ drop (length needle) hay
  | otherwise = c : swap needle replacement cs

replaceOp :: FinishedOp -> FinishedOp -> [FinishedOp] -> [FinishedOp]
replaceOp before after = map (\op -> if op == before then after else op)

-- | Single-position substitution; indices count into the fixed fixture
-- lists above, so an out-of-range index is a test bug.
replaceAt :: Int -> FinishedOp -> [FinishedOp] -> [FinishedOp]
replaceAt n op code = take n code ++ [op] ++ drop (n + 1) code

-- | The byte-store row for sat Pap @argReps@ tags: @bastore@ decodes
-- to its own op and re-encodes byte-identically through the carrier.
-- Validation is per-op unconditional (as for @aastore@/@lastore@), so
-- the carrier round-trip is the discriminating row here. The tag-fill
-- emission itself is owned by the sat lane with its word-rep proofs.
byteStoreRow :: IO ()
byteStoreRow = do
  let text = encodeFinishedMethod sampleMethod
      swapped = swap "\"op\":\"aastore\"" "\"op\":\"bastore\"" text
  case parseFinishedMethod swapped of
    Left why -> ioError (userError ("bastore method refused: " ++ why))
    Right back -> do
      assert "bastore op decodes" (FArrayStoreByte `elem` fmCode back)
      assert "bastore method re-encodes byte-identically"
        (encodeFinishedMethod back == swapped)

-- | The captured-thunk gate control: a real emitted valid allocation
-- admits through 'checkCaptureThunkWindows', while a mutated unlisted
-- static, a non-captured target row, an undeclared target, a mixed
-- strict initializer, and an undeclared inner body all refuse with
-- their precise messages. The window below mirrors the lazy
-- print-finale 'allocCaptureThunk' emission op-for-op (8-op bank
-- scratch stage, 5-op captureWords copy, 5-op captureRefs copy, then
-- the constructor against the owned infos window into local 2).
captureThunkInfo :: MethodInfo
captureThunkInfo = MethodInfo 52 Thunk "b52" 1 1 0 1 0 True

captureAllocWindow :: String -> Int -> [FinishedOp]
captureAllocWindow own idx =
  [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 1
  , FArrayLoadLong, FArrayStoreLong
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 1
  , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J", FStoreRef 3
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
  , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;", FStoreRef 4
  , FNew "ghcjvm.rts.Thunk", FDup
  , FLoadRef 0, FGetField own "infos" "[Lghcjvm/rts/Info;", FLdcInt idx
  , FArrayLoad
  , FLoadRef 3, FLoadRef 4
  , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V", FStoreRef 2
  ]

captureTargetMethod :: FinishedMethod
captureTargetMethod = FinishedMethod
  vIdent owner "b52" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 5
  [captureThunkInfo]
  [FLabel "b52", FLdcInt 0, FIReturn]

captureCallerMethod :: FinishedMethod
captureCallerMethod = FinishedMethod
  vIdent owner "b50" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 5
  [MethodInfo 50 ReturnPoint "b50" 1 0 1 0 0 False]
  ([FLabel "b50"] ++ captureAllocWindow owner 52 ++ [FLdcInt 0, FIReturn])

capturedThunkGate :: IO ()
capturedThunkGate = do
  let entry = vIdent
      privates = [(entry, 52)]
      provided = [entry]
      labels = [(entry, 50), (entry, 52)]
      gate = checkCaptureThunkWindows "captured-thunk control" privates provided labels
  assert "captured-thunk dispatch sees the allocating caller" (isCapturedThunkMethod captureCallerMethod)
  assert "captured-thunk dispatch sees the entered inner body" (isCapturedThunkMethod captureTargetMethod)
  assert "real emitted valid allocation admits"
    (gate [captureTargetMethod] captureCallerMethod == Right ())
  assert "entered inner body admits on its declared row"
    (gate [captureTargetMethod] captureTargetMethod == Right ())
  let unlisted = replaceOp
        (FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J")
        (FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)J")
        (fmCode captureCallerMethod)
  assert "mutated unlisted static target refuses"
    (isLeft (gate [captureTargetMethod] captureCallerMethod { fmCode = unlisted }))
  let nonThunk = captureTargetMethod { fmInfos = [MethodInfo 52 ReturnPoint "b52" 1 0 1 0 0 False] }
  assert "non-captured target row refuses"
    (isLeft (gate [nonThunk] captureCallerMethod))
  assert "undeclared target refuses"
    (isLeft (checkCaptureThunkWindows "captured-thunk control" [] provided labels [captureTargetMethod] captureCallerMethod))
  let mixed = fmCode captureCallerMethod
        ++ [FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V"]
  assert "mixed strict initializer refuses"
    (isLeft (gate [captureTargetMethod] captureCallerMethod { fmCode = mixed }))
  assert "undeclared inner body refuses"
    (isLeft (checkCaptureThunkWindows "captured-thunk control" [] provided labels [captureTargetMethod] captureTargetMethod))

-- | Ordinary-sibling + captured-row FULL-carrier regression: an
-- ordinary sibling method validates on the full carrier
-- ('validateFinishedMethodWithPrivateInfos') in a module whose
-- privateInfos also carry a captured W1 row, and the captured row's
-- own method validates on the same full carrier. A private row
-- resolving to a neither-closed-nor-captured row still refuses, so
-- the family split is not a blanket bypass. Mirrors the root
-- reproducer (ordinary-alone Right; captured-entered Right;
-- ordinary-with-captured-private Left before the fix).
ordinarySiblingCarrier :: IO ()
ordinarySiblingCarrier = do
  let entry = vIdent
      ordinary = FinishedMethod vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [MethodInfo 0 Function "b0" 1 0 0 0 0 False]
        [FLabel "b0", FLdcInt 0, FIReturn]
      captured = FinishedMethod vIdent owner "b1" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [MethodInfo 1 Thunk "b1" 1 1 0 1 0 True]
        [FLabel "b1", FLdcInt 0, FIReturn]
      provided = [entry]
      labels = [(entry, 0), (entry, 1)]
      privates = [(entry, 1)]
      full = validateFinishedMethodWithPrivateInfos privates provided labels [ordinary, captured]
  assert "ordinary sibling admits beside a captured private row" (full ordinary == Right ())
  assert "captured row admits on its own full carrier" (full captured == Right ())
  let stray = captured { fmInfos = [MethodInfo 1 Function "b1" 1 0 0 0 0 False] }
  assert "neither-closed-nor-captured private row still refuses"
    (isLeft (validateFinishedMethodWithPrivateInfos privates provided labels [ordinary, stray] ordinary))

-- | The exact strict @Thunk(Info)@ allocation window the ordinary
-- private-thunk lane emits: reserve prefix, then @new@/@dup@, the
-- owned @infos@ window at the declared private target index, the
-- strict initializer into a local, and the immediate REF-frame
-- rooting. Mirrors the 'allocation' gate op-for-op.
strictAllocWindow :: String -> Int -> Int -> [FinishedOp]
strictAllocWindow own idx slot =
  [ FNew "ghcjvm.rts.Thunk", FDup
  , FLoadRef 0, FGetField own "infos" "[Lghcjvm/rts/Info;", FLdcInt idx
  , FArrayLoad
  , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V", FStoreRef slot
  , FLoadRef 1, FLoadRef slot
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
  , FLoadRef 1
  , FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  ]

-- | Strict-allocation target geometry: a valid old strict allocation
-- admits against its closed target, while the same site retargeted at
-- a captured W1 row refuses, even though the captured row stays a
-- declared private for its own family. The ordinary sibling beside
-- captured rows still admits (covered by 'ordinarySiblingCarrier').
strictAllocTargetGeometry :: IO ()
strictAllocTargetGeometry = do
  let entry = vIdent
      primary = FinishedMethod vIdent owner "b59" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [MethodInfo 59 Function "b59" 1 0 0 0 0 False]
        [FLabel "b59", FLdcInt 0, FIReturn]
      caller = FinishedMethod vIdent owner "b60" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
        [MethodInfo 60 Thunk "b60" 0 0 0 0 0 False]
        ([FLabel "b60", FLoadRef 1, FLdcInt 0, FLdcInt 2
         , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "b60ok"
         , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
         , FIReturn, FLabel "b60ok"]
         ++ strictAllocWindow owner 62 2 ++ [FIReturn])
      closed = FinishedMethod vIdent owner "b62" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [MethodInfo 62 Thunk "b62" 0 0 0 0 0 False]
        [FLabel "b62", FLdcInt 0, FIReturn]
      captured = FinishedMethod vIdent owner "b62" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [MethodInfo 62 Thunk "b62" 1 1 0 1 0 True]
        [FLabel "b62", FLdcInt 0, FIReturn]
      privates = [(entry, 60), (entry, 62)]
      provided = [entry]
      labels = [(entry, 59), (entry, 60), (entry, 62)]
  assert "valid old strict allocation admits against its closed target"
    (validateFinishedMethodWithPrivateInfos privates provided labels [primary, caller, closed] caller == Right ())
  assert "strict allocation retargeted at a captured row refuses"
    (isLeft (validateFinishedMethodWithPrivateInfos privates provided labels [primary, caller, captured] caller))

-- | Typed ThreadId/status carrier: the parked awaitPark snapshot seam.
-- An @aload@ reference-slot load (@FLoadRef@) feeds the @ThreadId@
-- checkcast, which must feed the exact @ThreadOps.status@ static; the
-- returned @int[]@ snapshot stages into a reference local and unpacks
-- through the typed @iaload@ carrier into an int local. A word
-- (@FLoadWord@) or int (@FLoadInt@) feed refuses here exactly as in the
-- Java windows (which pin @aload@), and forged status descriptors or
-- unlisted ThreadOps entries refuse. No JVM execution: structural
-- validation facts only.
threadIdStatusCarrier :: IO ()
threadIdStatusCarrier = do
  let (provided, labelMap) = pools
      tid = "ghcjvm.rts.ThreadId"
      status = FInvokeStatic "ghcjvm.rts.ThreadOps" "status" "(Lghcjvm/rts/ThreadId;)[I"
      snapshot =
        [ FLoadRef 2
        , FCheckCast tid
        , status
        , FStoreRef 3
        , FLoadRef 3, FLdcInt 0, FArrayLoadInt, FStoreInt 4
        , FLdcInt 0, FIReturn
        ]
      method = sampleMethod { fmCode = snapshot, fmMaxLocals = 5 }
      run code locals =
        let m = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [m] m
  assert "ThreadId status snapshot window validates" (run snapshot 5 == Right ())
  let text = encodeFinishedMethod method
  case parseFinishedMethod text of
    Left why -> ioError (userError ("snapshot method refused: " ++ why))
    Right back -> do
      assert "snapshot method round-trips" (back == method)
      assert "snapshot method re-encodes byte-identically"
        (encodeFinishedMethod back == text)
      assert "snapshot unpack rides the typed iaload carrier"
        (FArrayLoadInt `elem` fmCode back)
  assert "word-fed ThreadId cast refuses"
    (isLeft (run (replaceAt 0 (FLoadWord 2) snapshot) 5))
  assert "int-fed ThreadId cast refuses"
    (isLeft (run (replaceAt 0 (FLoadInt 2) snapshot) 5))
  assert "forged ThreadOps.status descriptor refuses"
    (isLeft (run (replaceAt 2
      (FInvokeStatic "ghcjvm.rts.ThreadOps" "status" "(Lghcjvm/rts/ThreadId;)[J") snapshot) 5))
  assert "unlisted ThreadOps entry refuses"
    (isLeft (run (replaceAt 2
      (FInvokeStatic "ghcjvm.rts.ThreadOps" "fork" "(Lghcjvm/rts/ThreadId;)[I") snapshot) 5))
  assert "iaload with an operand key refuses"
    (isLeft (parseFinishedMethod (swap "\"op\":\"iaload\"" "\"op\":\"iaload\",\"slot\":0" text)))

-- | The resumed bank-fed int-array restore: the reference bank erases the
-- snapshot to @Object@, so the exact @[I@ cast must precede the indexed
-- @iaload@ lanes (mirroring the parked first-resume unpack). The direct
-- status-on-stack positive above misses this erasure: only the bank-fed
-- window exercises the cast. A forged array target, a non-bank feed, or
-- a cast that does not feed an indexed lane all refuse. No JVM
-- execution: structural validation facts only.
intArrayBankRestore :: IO ()
intArrayBankRestore = do
  let (provided, labelMap) = pools
      bankLoad =
        [ FLoadRef 1
        , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        , FLdcInt 0
        , FArrayLoad
        ]
      restore =
        bankLoad
          ++ [ FCheckCast "[I"
             , FDup, FLdcInt 0, FArrayLoadInt, FI2L, FStoreWord 2
             , FDup, FLdcInt 1, FArrayLoadInt, FI2L, FStoreWord 4
             , FLdcInt 2, FArrayLoadInt, FI2L, FStoreWord 6
             , FLdcInt 0, FIReturn
             ]
      run code locals =
        let m = sampleMethod { fmCode = code, fmMaxLocals = locals }
        in validateFinishedMethod provided labelMap [m] m
      method = sampleMethod { fmCode = restore, fmMaxLocals = 8 }
  assert "bank-fed int-array restore validates" (run restore 8 == Right ())
  let text = encodeFinishedMethod method
  case parseFinishedMethod text of
    Left why -> ioError (userError ("restore method refused: " ++ why))
    Right back -> do
      assert "restore method round-trips" (back == method)
      assert "restore method re-encodes byte-identically"
        (encodeFinishedMethod back == text)
      assert "restore carries the exact int-array cast into indexed iaload"
        (FCheckCast "[I" `elem` fmCode back && FArrayLoadInt `elem` fmCode back)
  assert "forged long-array cast refuses"
    (isLeft (run (replaceOp (FCheckCast "[I") (FCheckCast "[J") restore) 8))
  assert "int-array cast without the bank feed refuses"
    (isLeft (run (FLoadRef 3 : FCheckCast "[I"
      : drop 4 restore) 8))
  assert "int-array cast without an indexed iaload use refuses"
    (isLeft (run (bankLoad ++ [FCheckCast "[I", FPop, FLdcInt 0, FIReturn]) 8))
  assert "int-array cast from an out-of-capacity bank index refuses"
    (isLeft (run (replaceOp (FLdcInt 0) (FLdcInt 64) restore) 8))

-- | Combined atomic-entry admission: the STM bypass entry carries one
-- explicit outer-continuation reserve with the exact (0,1)
-- payload-free or (0,2) saved-payload word\/ref budget and its
-- untouched reserveFailed return, the exact saved-payload\/owned-resume
-- Info install, then exactly one AtomicallyFrame.push bool install
-- whose success edge re-enters the SAME slot action or Pap window
-- through Stm.enterNullaryAction. The (0,2) variant carries exactly
-- one TVar save between the outer failure edge and pushInfo, loading
-- the slot stored from the method's single newTVar call. Each refusal
-- flips exactly one window rule (budget, outer failure edge, install,
-- re-entry identity, branch target, stray push, receiver, push failure
-- terminal, truncation, operand count, save budget, missing save,
-- save slot, save window, doubled save), and the legacy two-operand
-- explicit-reserve refusal keeps its byte-identical message. No JVM
-- execution: structural facts about validation only.
atomicEntryAdmission :: IO ()
atomicEntryAdmission = do
  let (provided, labelMap) = pools
      reserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
      failed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      pushInfo = FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      pushR = FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
      newTVar = FInvokeStatic "ghcjvm.rts.Stm" "newTVar" "(Ljava/lang/Object;)Lghcjvm/rts/TVar;"
      pushW = FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V"
      atomicPush = FInvokeStatic "ghcjvm.rts.AtomicallyFrame" "push"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z"
      retryPush = FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
      enterNullary = FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      pap idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad
        , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
        ]
      entryInfo = MethodInfo 0 Function "b0" 1 0 0 0 0 False
      resumeInfoOnce = MethodInfo 1 ReturnPoint "b0res" 1 0 1 0 0 False
      workerInfo = MethodInfo 3 Function "w" 1 0 0 0 0 False
      workerInfoFour = MethodInfo 4 Function "w4" 1 0 0 0 0 False
      install =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1, reserve, FIfNe "b0res"
        , FLoadRef 1, failed, FIReturn, FLabel "b0res"
        , FLoadRef 1
        , FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 1, FArrayLoad, pushInfo
        , FLoadRef 1, FLoadRef 6, atomicPush, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1, FLoadRef 6, enterNullary, FIReturn
        ]
      papInstall =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1, reserve, FIfNe "b0res"
        , FLoadRef 1, failed, FIReturn, FLabel "b0res"
        , FLoadRef 1
        , FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 1, FArrayLoad, pushInfo
        , FLoadRef 1 ] ++ pap 3 ++
        [ atomicPush, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1 ] ++ pap 3 ++
        [ enterNullary, FIReturn ]
      legacyShape =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1, reserve, FIfNe "go"
        , FLoadRef 1, failed, FIReturn, FLabel "go", FLoadRef 1 ] ++ pap 3 ++ pap 4 ++
        [ retryPush, FIfNe "b0ok", FLoadRef 1, failed
        , FIReturn, FLabel "b0ok", FLoadRef 1 ] ++ pap 3 ++
        [ enterNullary, FIReturn ]
      twoOpAtomic =
        [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 1, reserve, FIfNe "go"
        , FLoadRef 1, failed, FIReturn, FLabel "go", FLoadRef 1 ] ++ pap 3 ++ pap 4 ++
        [ atomicPush, FIfNe "b0ok", FLoadRef 1, failed
        , FIReturn, FLabel "b0ok", FLoadRef 1 ] ++ pap 3 ++
        [ enterNullary, FIReturn ]
      -- The (0,2) saved-payload shape mirrors the real entry lowering:
      -- the statics-fed newTVar effect stored to local 2, the sat
      -- capture of that TVar into the action Pap in local 6 (empty
      -- words, one ref, one tag), the outer (0,2) reserve, the TVar
      -- save between the outer failure edge and pushInfo, then the
      -- same resume install, AtomicallyFrame.push and slot re-entry.
      ldInfo idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad ]
      tvarSave =
        [ FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad
        , newTVar, FStoreRef 2
        ]
      capture =
        [ FNewWordArray 0, FStoreRef 3
        , FNewRefArray 1, FDup, FLdcInt 0, FLoadRef 2, FArrayStore, FStoreRef 4
        , FNewByteArray 1, FDup, FLdcInt 0, FLdcInt 0, FArrayStoreByte, FStoreRef 5
        , FNew "ghcjvm.rts.Pap", FDup
        ] ++ ldInfo 3 ++
        [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
        , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
        ] ++ ldInfo 3 ++
        [ FLoadRef 3, FLoadRef 4, FLoadRef 5, FLdcInt 1
        , FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
            "(Lghcjvm.rts.Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
        , FStoreRef 6
        ]
      savedPrologue = [FLabel "b0"] ++ tvarSave ++ capture
      savedReserve =
        [ FLoadRef 1, FLdcInt 0, FLdcInt 2, reserve, FIfNe "b0res"
        , FLoadRef 1, failed, FIReturn, FLabel "b0res"
        ]
      savedTail =
        [ FLoadRef 1
        , FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 1, FArrayLoad, pushInfo
        , FLoadRef 1, FLoadRef 6, atomicPush, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1, FLoadRef 6, enterNullary, FIReturn
        ]
      savedInstall = savedPrologue ++ savedReserve
        ++ [FLoadRef 1, FLoadRef 2, pushR] ++ savedTail
      method infos code locals = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash locals infos code
      run infos code locals =
        let m = method infos code locals
        in validateFinishedMethod provided labelMap [m] m
  assert "combined atomic entry installs the owned resume and re-enters the same slot action"
    (run [entryInfo, resumeInfoOnce] install 7 == Right ())
  assert "combined atomic entry admits the Pap-window action with same re-entry"
    (run [entryInfo, resumeInfoOnce, workerInfo] papInstall 2 == Right ())
  assert "combined atomic entry with an altered word budget refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (replaceAt 3 (FLdcInt 2) install) 7))
  assert "combined atomic entry with a rewritten outer failure return refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (replaceAt 8 FPop install) 7))
  assert "combined atomic entry without its resume install refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (take 15 install ++ drop 16 install) 7))
  assert "combined atomic entry with a mismatched re-entry slot refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (replaceAt 25 (FLoadRef 7) install) 7))
  assert "combined atomic entry with a retargeted push branch refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (replaceAt 19 (FIfNe "b0") install) 7))
  assert "combined atomic entry with a stray word push refuses"
    (isLeft (run [entryInfo, resumeInfoOnce]
      (take 26 install ++ [FLoadRef 1, FLdcLong 4, pushW] ++ drop 26 install) 7))
  assert "combined atomic entry with a wrong outer receiver refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (replaceAt 1 (FLoadRef 0) install) 7))
  assert "combined atomic entry with a rewritten push failure terminal refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (replaceAt 22 (FLdcInt 0) install) 7))
  assert "combined atomic entry with a truncated tail refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (take 27 install) 7))
  assert "combined atomic entry with a forged action Pap triple refuses"
    (isLeft (run [entryInfo, resumeInfoOnce, workerInfo]
      (replaceAt 21 (FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I") papInstall) 2))
  assert "two-operand atomically install with reserve still refuses"
    (isLeft (run [entryInfo, resumeInfoOnce, workerInfo, workerInfoFour] twoOpAtomic 2))
  assert "combined atomic entry admits the (0,2) TVar-save shape of the real entry lowering"
    (run [entryInfo, resumeInfoOnce] savedInstall 7 == Right ())
  assert "combined atomic entry with a (0,1) budget and a TVar save refuses"
    (isLeft (run [entryInfo, resumeInfoOnce]
      (take 11 install ++ [FLoadRef 2, pushR, FLoadRef 1] ++ drop 11 install) 7))
  assert "combined atomic entry with a (0,2) budget and no TVar save refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (savedPrologue ++ savedReserve ++ savedTail) 7))
  assert "combined atomic entry with a save loading a non-newTVar slot refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (savedPrologue ++ savedReserve
      ++ [FLoadRef 1, FLoadRef 3, pushR] ++ savedTail) 7))
  assert "combined atomic entry with the save outside the failure-edge window refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (savedPrologue
      ++ [FLoadRef 1, FLoadRef 2, pushR] ++ savedReserve ++ savedTail) 7))
  assert "combined atomic entry with a doubled TVar save refuses"
    (isLeft (run [entryInfo, resumeInfoOnce] (savedPrologue ++ savedReserve
      ++ [FLoadRef 1, FLoadRef 2, pushR, FLoadRef 1, FLoadRef 2, pushR] ++ savedTail) 7))
  assert "legacy explicit-reserve refusal stays byte-identical"
    (checkFrameDiscipline "ctx" legacyShape
      == Left ("bool frame push carries an explicit reserve at ctx"))

-- | Expected-RETURN guarded staged-Apply admission: a prefix 'applyRef'
-- or 'applyWord' whose Pap is source-proven constructed with formal
-- arityLeft>1 (the word-only worker2 chain of one 'applyWord', or the
-- ref+word worker3 chain of 'applyRef' then 'applyWord') may guard its
-- status through the exact DUP\/LDC(-2)\/IADD\/IFEQ\/IRETURN\/LABEL\/POP
-- window: an unexpected status returns untouched while only the
-- expected RETURN (2) pops the duplicate and continues. The final
-- 'applyVoid' status is still returned immediately, and the generic
-- immediate-return rule stays for everything else. Each refusal flips
-- exactly one window rule (guard constant, edge label, dropped
-- unexpected status, unguarded void, chain shape, formal arity).
-- No JVM execution: structural facts about validation only.
stagedApplyGuard :: IO ()
stagedApplyGuard = do
  let (provided, labelMap) = pools
      applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      applyWord = FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
      applyVoid = FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      papWindow idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad
        , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
        ]
      guard ok = [FDup, FLdcInt (-2), FIAdd, FIfEq ok, FIReturn, FLabel ok, FPop]
      entryInfo = MethodInfo 0 Function "b0" 1 0 0 0 0 False
      w2Info = MethodInfo 1 Function "w2" 2 0 0 0 0 False
      w3Info = MethodInfo 1 Function "w3" 3 0 0 0 0 False
      bank0 = [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad]
      voidTail = [FLoadRef 1] ++ bank0 ++ [applyVoid, FIReturn]
      w2Code = [FLabel "b0", FLoadRef 1] ++ papWindow 1 ++ [FLdcLong 7, applyWord]
        ++ guard "ok1" ++ voidTail
      w3Code = [FLabel "b0", FLoadRef 1] ++ papWindow 1 ++ [FLoadRef 2, applyRef]
        ++ guard "ok1" ++ [FLoadRef 1] ++ bank0 ++ [FLdcLong 9, applyWord]
        ++ guard "ok2" ++ voidTail
      unrelated = [FLabel "b0"] ++ papWindow 1 ++ [FPop, FLoadRef 1, FLoadRef 2, FLdcLong 7, applyWord]
        ++ guard "ok1" ++ voidTail
      recreated = [FLabel "b0", FLoadRef 1] ++ papWindow 1 ++ [FLoadRef 2, applyRef]
        ++ guard "ok1" ++ [FLoadRef 1] ++ papWindow 1 ++ [FLdcLong 9, applyWord]
        ++ guard "ok2" ++ voidTail
      w2Double = take 16 w2Code ++ [FLoadRef 1] ++ papWindow 1 ++ [FLdcLong 9, applyWord]
        ++ guard "ok2" ++ [FLoadRef 1, FLoadRef 2, applyVoid, FIReturn]
      wSwap = [FLabel "b0", FLoadRef 1] ++ papWindow 1 ++ [FLdcLong 7, applyWord]
        ++ guard "ok1" ++ [FLoadRef 1] ++ papWindow 1 ++ [FLoadRef 2, applyRef]
        ++ guard "ok2" ++ [FLoadRef 1, FLoadRef 2, applyVoid, FIReturn]
      method infos code locals = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash locals infos code
      run infos code locals =
        let m = method infos code locals
        in validateFinishedMethod provided labelMap [m] m
  assert "staged word-only worker2 guards one applyWord and returns the final void"
    (run [entryInfo, w2Info] w2Code 3 == Right ())
  assert "staged ref+word worker3 guards applyRef then applyWord and returns the final void"
    (run [entryInfo, w3Info] w3Code 3 == Right ())
  assert "an unrelated Pap does not prove the actual staged target"
    (isLeft (run [entryInfo, w2Info] unrelated 3))
  assert "a later stage cannot recreate the original unsaturated Pap"
    (isLeft (run [entryInfo, w3Info] recreated 3))
  assert "the final void consumes the preceding Pap result"
    (isLeft (run [entryInfo, w2Info]
      (take 16 w2Code ++ [FLoadRef 1, FLoadRef 2, applyVoid, FIReturn]) 3))
  assert "staged guard with an altered constant refuses"
    (isLeft (run [entryInfo, w2Info] (replaceOp (FLdcInt (-2)) (FLdcInt (-3)) w2Code) 3))
  assert "staged guard with a retargeted edge refuses"
    (isLeft (run [entryInfo, w2Info] (replaceOp (FIfEq "ok1") (FIfEq "b0") w2Code) 3))
  assert "staged guard that drops the unexpected status refuses"
    (isLeft (run [entryInfo, w2Info] (replaceAt 13 FPop w2Code) 3))
  assert "staged applyVoid still returns immediately"
    (isLeft (run [entryInfo, w2Info] (replaceAt (length w2Code - 1) FPop w2Code) 3))
  assert "staged guard never continues through applyVoid"
    (isLeft (run [entryInfo, w2Info] (take (length w2Code - 1) w2Code ++ guard "ok2") 3))
  assert "staged double-word chain refuses"
    (isLeft (run [entryInfo, w2Info] w2Double 3))
  assert "staged swapped chain refuses"
    (isLeft (run [entryInfo, w3Info] wSwap 3))
  assert "staged word-only formal without arityLeft refuses"
    (isLeft (run [entryInfo, w2Info { miFormalArity = 1 }] w2Code 3))
  assert "staged ref+word formal without arityLeft refuses"
    (isLeft (run [entryInfo, w3Info { miFormalArity = 2 }] w3Code 3))

-- | Constructed-Pap staged-Apply admission: the Handler/NestedHandler
-- force methods build the worker Pap with NEW (never 'Pap.ofFunction')
-- through the exact descriptor/worker/empty-env/arityLeft/ASTORE window,
-- then stage it through the [word] (arityLeft 2) or [ref,word]
-- (arityLeft 3) Apply chain with exact guards, Fiber.r[0] stage targets
-- and an immediately returned final applyVoid. The standalone positives
-- below mirror the actual force streams (the full Handler force with
-- its reserve/unbox prologue, the NestedHandler Apply tail); the
-- worker FUNCTION row rides in-method because the standalone run
-- supplies no sibling module methods, while the real join resolves it
-- across the module. Each refusal flips exactly one new-window rule
-- (first-apply target, arityLeft, operand feed, guard edge/constant,
-- final void, store-to-target gap, inter-stage gap, subsequent target,
-- worker kind/formal/declaration, missing constructor). No JVM
-- execution: structural facts about validation only.
constructedPapStaging :: IO ()
constructedPapStaging = do
  let (provided, labelMap) = pools
      reserveSegment = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      failed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      pushInfo = FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      popR = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      applyWord = FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
      applyVoid = FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      w1 = "ghcjvm.rts.Con$W1"
      papInit = FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
        "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
      papDesc = FInvokeStatic "ghcjvm.rts.Pap" "descriptor"
        "(Ljava/lang/String;)Lghcjvm/rts/Info;"
      guard ok = [FDup, FLdcInt (-2), FIAdd, FIfEq ok, FIReturn, FLabel ok, FPop]
      ldInfo idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad ]
      construct worker arity ws rs ts action =
        [ FNewWordArray 0, FStoreRef ws, FNewRefArray 0, FStoreRef rs
        , FNewByteArray 0, FStoreRef ts, FNew "ghcjvm.rts.Pap", FDup
        ] ++ ldInfo worker ++
        [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;", papDesc
        ] ++ ldInfo worker ++
        [ FLoadRef ws, FLoadRef rs, FLoadRef ts, FLdcInt arity, papInit, FStoreRef action
        ]
      bankRef0 = [FLoadRef 1, rBank, FLdcInt 0, FArrayLoad]
      forceInfo = MethodInfo 0 ReturnPoint "b0" 1 0 1 0 0 False
      entryInfo = MethodInfo 0 Function "b0" 1 0 0 0 0 False
      worker2 = MethodInfo 7 Function "w" 2 0 0 0 0 False
      worker3 = MethodInfo 7 Function "w" 3 0 0 0 0 False
      handlerForce =
        [ FLabel "b0"
        , FLoadRef 1, FLdcInt 0, FLdcInt 1, reserveSegment, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1, popR, FPop
        ] ++ bankRef0 ++
        [ FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 2
        ] ++ construct 7 2 4 5 6 7 ++
        [ FLoadRef 1 ] ++ ldInfo 3 ++ [ pushInfo
        , FLoadRef 1, FLoadRef 7, FLoadWord 2, applyWord
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      nestedTail =
        [ FLabel "b0" ] ++ construct 7 3 4 5 6 7 ++
        [ FLoadRef 1 ] ++ ldInfo 3 ++ [ pushInfo
        , FLoadRef 1, FLoadRef 7, FLoadRef 8, applyRef
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++ [ FLoadWord 2, applyWord
        ] ++ guard "b0g2" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      noPapTail =
        [ FLabel "b0", FLoadRef 1, FLoadRef 7, FLoadWord 2, applyWord
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      method infos code locals = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash locals infos code
      run infos code locals =
        let m = method infos code locals
        in validateFinishedMethod provided labelMap [m] m
      runH = run [forceInfo, worker2]
      runN = run [entryInfo, worker3]
  assert "constructed Pap admits the full Handler force with its word chain"
    (runH handlerForce 8 == Right ())
  assert "constructed Pap admits the NestedHandler ref+word Apply tail"
    (runN nestedTail 9 == Right ())
  assert "constructed chain with an altered first-apply target refuses"
    (isLeft (runH (replaceAt 51 (FLoadRef 5) handlerForce) 8))
  assert "constructed chain with an altered arityLeft refuses"
    (isLeft (runH (replaceAt 41 (FLdcInt 4) handlerForce) 8))
  assert "constructed chain with an altered word operand refuses"
    (isLeft (runH (replaceAt 52 (FLoadRef 2) handlerForce) 8))
  assert "constructed chain with a retargeted guard edge refuses"
    (isLeft (runH (replaceAt 57 (FIfEq "b0ok") handlerForce) 8))
  assert "constructed chain with an altered guard constant refuses"
    (isLeft (runH (replaceOp (FLdcInt (-2)) (FLdcInt (-3)) handlerForce) 8))
  assert "constructed chain with a non-immediate final void refuses"
    (isLeft (runH (replaceAt 67 FPop handlerForce) 8))
  assert "constructed chain without its resume install refuses"
    (isLeft (runH (take 44 handlerForce ++ drop 50 handlerForce) 8))
  assert "constructed chain with its action slot overwritten before the stage refuses"
    (isLeft (runH (take 44 handlerForce ++ [FStoreRef 7] ++ drop 44 handlerForce) 8))
  assert "constructed chain with a non-r0 subsequent target refuses"
    (isLeft (runH (replaceAt 64 (FLdcInt 1) handlerForce) 8))
  assert "constructed chain with a non-FUNCTION worker refuses"
    (isLeft (run [forceInfo, worker2 { miKind = ReturnPoint }] handlerForce 8))
  assert "constructed chain with a mismatched worker formal refuses"
    (isLeft (run [forceInfo, worker2 { miFormalArity = 3 }] handlerForce 8))
  assert "constructed chain with an undeclared worker row refuses"
    (isLeft (runH (replaceOp (FLdcInt 7) (FLdcInt 9) handlerForce) 8))
  assert "constructed chain with split descriptor and worker rows refuses"
    (isLeft (runH (replaceAt 36 (FLdcInt 9) handlerForce) 8))
  assert "constructed chain with an unrelated first-apply action refuses"
    (isLeft (runN (replaceAt 32 (FLoadRef 4) nestedTail) 9))
  assert "constructed chain with a swapped prefix order refuses"
    (isLeft (runN (replaceAt 34 applyWord nestedTail) 9))
  assert "constructed chain with a gap between stages refuses"
    (isLeft (runN (take 42 nestedTail ++ [FLoadRef 2] ++ drop 42 nestedTail) 9))
  assert "constructed chain with an altered second-stage feed refuses"
    (isLeft (runN (replaceAt 47 (FLoadRef 2) nestedTail) 9))
  assert "constructed ref chain with an altered guard constant refuses"
    (isLeft (runN (replaceAt 36 (FLdcInt (-3)) nestedTail) 9))
  assert "constructed ref chain with a non-immediate final void refuses"
    (isLeft (runN (replaceAt 62 FPop nestedTail) 9))
  assert "guarded applies without any Pap construction refuse"
    (isLeft (run [entryInfo, worker2] noPapTail 8))

-- | Shared-empty-env Pap staging: the empty-sat lowering shares the
-- runtime's canonical empty environment through the admitted
-- @Pap.ofFunction@ triple over the action row (no env arrays, no
-- @FNew@, no clone), then stages it through the same [word]
-- (arityLeft 2) or [ref,word] (arityLeft 3) Apply chain the cloning
-- path proves: exact guards, Fiber.r[0] stage targets and an
-- immediately returned final applyVoid. The standalone positives
-- below mirror the force streams with the 6-op ofFunction
-- construction in place of the 24-op cloning window; the worker
-- FUNCTION row rides in-method because the standalone run supplies
-- no sibling module methods, while the real join resolves it across
-- the module. Each refusal flips exactly one shared-empty rule
-- (first-apply target, word operand, guard edge/constant, final
-- void, resume install, store-to-target overwrite, subsequent
-- target, worker kind/formal/declaration, ofFunction triple,
-- action slot floor, cloning intrusion, second-stage feed, gap).
-- No JVM execution: structural facts about validation only.
sharedEmptyPapStaging :: IO ()
sharedEmptyPapStaging = do
  let (provided, labelMap) = pools
      reserveSegment = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      failed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      pushInfo = FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      popR = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      applyWord = FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
      applyVoid = FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      w1 = "ghcjvm.rts.Con$W1"
      ofFunction = FInvokeStatic "ghcjvm.rts.Pap" "ofFunction"
        "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
      papDesc = FInvokeStatic "ghcjvm.rts.Pap" "descriptor"
        "(Ljava/lang/String;)Lghcjvm/rts/Info;"
      guard ok = [FDup, FLdcInt (-2), FIAdd, FIfEq ok, FIReturn, FLabel ok, FPop]
      ldInfo idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad ]
      ofConstruct worker action = ldInfo worker ++ [ofFunction, FStoreRef action]
      bankRef0 = [FLoadRef 1, rBank, FLdcInt 0, FArrayLoad]
      forceInfo = MethodInfo 0 ReturnPoint "b0" 1 0 1 0 0 False
      entryInfo = MethodInfo 0 Function "b0" 1 0 0 0 0 False
      worker2 = MethodInfo 7 Function "w" 2 0 0 0 0 False
      worker3 = MethodInfo 7 Function "w" 3 0 0 0 0 False
      sharedForce =
        [ FLabel "b0"
        , FLoadRef 1, FLdcInt 0, FLdcInt 1, reserveSegment, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1, popR, FPop
        ] ++ bankRef0 ++
        [ FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 2
        ] ++ ofConstruct 7 7 ++
        [ FLoadRef 1 ] ++ ldInfo 3 ++ [ pushInfo
        , FLoadRef 1, FLoadRef 7, FLoadWord 2, applyWord
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      sharedNested =
        [ FLabel "b0" ] ++ ofConstruct 7 7 ++
        [ FLoadRef 1 ] ++ ldInfo 3 ++ [ pushInfo
        , FLoadRef 1, FLoadRef 7, FLoadRef 8, applyRef
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++ [ FLoadWord 2, applyWord
        ] ++ guard "b0g2" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      method infos code locals = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash locals infos code
      run infos code locals =
        let m = method infos code locals
        in validateFinishedMethod provided labelMap [m] m
      runH = run [forceInfo, worker2]
      runN = run [entryInfo, worker3]
  assert "shared-empty Pap admits the force word chain over ofFunction"
    (runH sharedForce 8 == Right ())
  assert "shared-empty Pap admits the ref+word Apply tail over ofFunction"
    (runN sharedNested 9 == Right ())
  assert "shared-empty chain with an altered first-apply target refuses"
    (isLeft (runH (replaceAt 33 (FLoadRef 5) sharedForce) 8))
  assert "shared-empty chain with an altered word operand refuses"
    (isLeft (runH (replaceAt 34 (FLoadRef 2) sharedForce) 8))
  assert "shared-empty chain with a retargeted guard edge refuses"
    (isLeft (runH (replaceAt 39 (FIfEq "b0ok") sharedForce) 8))
  assert "shared-empty chain with an altered guard constant refuses"
    (isLeft (runH (replaceOp (FLdcInt (-2)) (FLdcInt (-3)) sharedForce) 8))
  assert "shared-empty chain with a non-immediate final void refuses"
    (isLeft (runH (replaceAt 49 FPop sharedForce) 8))
  assert "shared-empty chain without its resume install refuses"
    (isLeft (runH (take 26 sharedForce ++ drop 32 sharedForce) 8))
  assert "shared-empty chain with its action slot overwritten before the stage refuses"
    (isLeft (runH (take 26 sharedForce ++ [FStoreRef 7] ++ drop 26 sharedForce) 8))
  assert "shared-empty chain with a non-r0 subsequent target refuses"
    (isLeft (runH (replaceAt 46 (FLdcInt 1) sharedForce) 8))
  assert "shared-empty chain with a non-FUNCTION worker refuses"
    (isLeft (run [forceInfo, worker2 { miKind = ReturnPoint }] sharedForce 8))
  assert "shared-empty chain with a mismatched worker formal refuses"
    (isLeft (run [forceInfo, worker2 { miFormalArity = 3 }] sharedForce 8))
  assert "shared-empty chain with an undeclared worker row refuses"
    (isLeft (runH (replaceOp (FLdcInt 7) (FLdcInt 9) sharedForce) 8))
  assert "shared-empty chain with a swapped construction triple refuses"
    (isLeft (runH (replaceAt 24 papDesc sharedForce) 8))
  assert "shared-empty chain with a receiver action slot refuses"
    (isLeft (runH (replaceAt 25 (FStoreRef 1) sharedForce) 8))
  assert "shared-empty chain with a cloning intrusion refuses"
    (isLeft (runH (take 20 sharedForce ++ [FNew "ghcjvm.rts.Pap"] ++ drop 20 sharedForce) 8))
  assert "shared-empty ref chain with an altered second-stage feed refuses"
    (isLeft (runN (replaceAt 29 (FLoadRef 2) sharedNested) 9))
  assert "shared-empty chain with a gap between stages refuses"
    (isLeft (runN (take 24 sharedNested ++ [FLoadRef 2] ++ drop 24 sharedNested) 9))

-- | Saved-ref TVar observe window: force-read resumes observe the saved
-- TVar through checkcast TVar into exactly one Stm.readTVarIO call
-- whose result is stored, straight-line or after the stable reserve.
-- The unguarded shape without the cast refuses (the JVM stream would
-- be unverifiable), a reload from another local refuses, a dropped
-- result refuses, and the push-back alternative still validates after
-- the stable reserve. No JVM execution: structural facts about
-- validation only.
tvarObserveWindow :: IO ()
tvarObserveWindow = do
  let (provided, labelMap) = pools
      popR = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      pushR = FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
      stableReserve = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      reserveFailed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      w1 = "ghcjvm.rts.Con$W1"
      tvar = "ghcjvm.rts.TVar"
      readTVarIO = FInvokeStatic "ghcjvm.rts.Stm" "readTVarIO" "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"
      savedInfo = resumeInfo { miIncomingW = 0, miIncomingR = 1, miSavedR = 1 }
      observe reload =
        [ FLoadRef 1, popR, FStoreRef 2
        , FLoadRef 1, rBank, FLdcInt 0, FArrayLoad
        , FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 4
        , FLoadRef reload, FCheckCast tvar, readTVarIO, FStoreRef 3
        ]
      straight = [FLoadRef 1, popR, FPop] ++ observe 2 ++ [FLdcInt 0, FIReturn]
      reservedPrefix =
        [ FLoadRef 1, FLdcInt 1, FLdcInt 0, stableReserve, FIfNe "resume"
        , FLoadRef 1, reserveFailed, FIReturn, FLabel "resume"
        , FLoadRef 1, popR, FPop
        ]
      reserved = reservedPrefix ++ observe 2 ++ [FLdcInt 0, FIReturn]
      unguarded =
        [ FLoadRef 1, popR, FPop
        , FLoadRef 1, popR, FStoreRef 2
        , FLoadRef 1, rBank, FLdcInt 0, FArrayLoad
        , FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 4
        , FLoadRef 2, readTVarIO, FStoreRef 3
        , FLdcInt 0, FIReturn
        ]
      dropped =
        [ FLoadRef 1, popR, FPop
        , FLoadRef 1, popR, FStoreRef 2
        , FLoadRef 1, rBank, FLdcInt 0, FArrayLoad
        , FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 4
        , FLoadRef 2, FCheckCast tvar, readTVarIO, FPop
        , FLdcInt 0, FIReturn
        ]
      pushBack = reservedPrefix
        ++ [ FLoadRef 1, popR, FStoreRef 2, FLoadRef 1, FLoadRef 2, pushR
           , FLdcInt 0, FIReturn
           ]
      method code locals = sampleMethod { fmInfos = [savedInfo], fmCode = code, fmMaxLocals = locals }
      run code locals =
        let m = method code locals
        in validateFinishedMethod provided labelMap [m] m
  assert "saved TVar observe validates straight-line with its checkcast"
    (run straight 6 == Right ())
  assert "saved TVar observe validates after the stable reserve with its checkcast"
    (run reserved 6 == Right ())
  assert "saved TVar observe without its TVar checkcast refuses"
    (isLeft (run unguarded 6))
  assert "saved TVar observe reloaded from another local refuses"
    (isLeft (run ([FLoadRef 1, popR, FPop] ++ observe 3 ++ [FLdcInt 0, FIReturn]) 6))
  assert "saved TVar observe with a dropped result refuses"
    (isLeft (run dropped 6))
  assert "saved REF push-back alternative still validates after the stable reserve"
    (run pushBack 3 == Right ())

-- | Saved-REF force TVar carry window: the nested private handler
-- force resume keeps its saved TVar in the Java local across the
-- atom unbox and the empty-env worker capture into the guarded
-- ref+word Apply chain. Both whole-method positives mirror the real
-- force lowering (with the stable reserve, and straight-line);
-- each refusal flips exactly one new rule. No JVM execution:
-- structural facts about validation only.
forceTvCarryWindow :: IO ()
forceTvCarryWindow = do
  let (provided, labelMap) = pools
      popR = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      reserveSegment = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      failed = FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      pushInfo = FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      applyWord = FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
      applyVoid = FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
      rBank = FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      w1 = "ghcjvm.rts.Con$W1"
      papInit = FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
        "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
      papDesc = FInvokeStatic "ghcjvm.rts.Pap" "descriptor"
        "(Ljava/lang/String;)Lghcjvm/rts/Info;"
      guard ok = [FDup, FLdcInt (-2), FIAdd, FIfEq ok, FIReturn, FLabel ok, FPop]
      ldInfo idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad ]
      construct fun arity ws rs ts action =
        [ FNewWordArray 0, FStoreRef ws, FNewRefArray 0, FStoreRef rs
        , FNewByteArray 0, FStoreRef ts, FNew "ghcjvm.rts.Pap", FDup
        ] ++ ldInfo fun ++
        [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;", papDesc
        ] ++ ldInfo fun ++
        [ FLoadRef ws, FLoadRef rs, FLoadRef ts, FLdcInt arity, papInit, FStoreRef action
        ]
      bankRef0 = [FLoadRef 1, rBank, FLdcInt 0, FArrayLoad]
      forceInfo = MethodInfo 3 ReturnPoint "b3" 1 0 1 0 1 False
      worker3 = MethodInfo 7 Function "w" 3 0 0 0 0 False
      method code locals = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash locals [forceInfo] code
      worker = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2 [worker3]
        [FLabel "w", FLdcInt 1, FIReturn]
      force =
        [ FLabel "b0"
        , FLoadRef 1, FLdcInt 0, FLdcInt 1, reserveSegment, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1, popR, FPop
        , FLoadRef 1, popR, FStoreRef 8
        ] ++ bankRef0 ++
        [ FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 2
        ] ++ construct 7 3 4 5 6 7 ++
        [ FLoadRef 1 ] ++ ldInfo 3 ++ [ pushInfo
        , FLoadRef 1, FLoadRef 7, FLoadRef 8, applyRef
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ FLoadWord 2, applyWord
        ] ++ guard "b0g2" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      straight = [FLabel "b0", FLoadRef 1, popR, FPop] ++ drop 13 force
      run code locals =
        let m = method code locals
        in validateFinishedMethod provided labelMap [worker, m] m
  assert "saved REF force carry validates the reserved force shape"
    (run force 9 == Right ())
  assert "saved REF force carry validates the straight-line force shape"
    (run straight 9 == Right ())
  assert "saved REF force carry reloaded from another local refuses"
    (isLeft (run (replaceAt 55 (FLoadRef 6) force) 9))
  assert "saved REF force carry with a forged intervening call refuses"
    (isLeft (run (take 36 force ++ [papDesc] ++ drop 36 force) 9))
  assert "saved REF force carry without the atom unbox refuses"
    (isLeft (run (take 20 force ++ drop 22 force) 9))
  assert "saved REF force carry feeding a different action refuses"
    (isLeft (run (replaceAt 54 (FLoadRef 4) force) 9))
  assert "saved REF force carry with a non-tv ref operand refuses"
    (isLeft (run (replaceAt 55 (FLoadWord 2) force) 9))
  assert "saved REF force carry with a mismatched arity refuses"
    (isLeft (run (replaceAt 44 (FLdcInt 2) force) 9))
  assert "saved REF force carry with tv aliased onto the word second half refuses"
    (run (replaceOp (FStoreRef 8) (FStoreRef 3) (replaceOp (FLoadRef 8) (FLoadRef 3) force)) 9
      == Left ("saved REF force carry tv aliases the unboxed word locals at method(hs/u/M.b0)"))
  assert "saved REF force carry with a capture scratch aliased onto the live word slot refuses"
    (run (replaceOp (FStoreRef 4) (FStoreRef 2) (replaceOp (FLoadRef 4) (FLoadRef 2) force)) 9
      == Left ("saved REF force carry capture slot aliases the live word locals at method(hs/u/M.b0)"))
  assert "saved REF force carry with applyWord loading a different word local refuses"
    (run (replaceOp (FLoadWord 2) (FLoadWord 3) force) 9
      == Left ("saved REF force carry applyWord does not reload the unboxed word local at method(hs/u/M.b0)"))
  let ofFunction = FInvokeStatic "ghcjvm.rts.Pap" "ofFunction"
        "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
      ofConstruct funIdx action = ldInfo funIdx ++ [ofFunction, FStoreRef action]
      forceShared =
        [ FLabel "b0"
        , FLoadRef 1, FLdcInt 0, FLdcInt 1, reserveSegment, FIfNe "b0ok"
        , FLoadRef 1, failed, FIReturn, FLabel "b0ok"
        , FLoadRef 1, popR, FPop
        , FLoadRef 1, popR, FStoreRef 8
        ] ++ bankRef0 ++
        [ FCheckCast w1, FGetField w1 "w0" "J", FStoreWord 2
        ] ++ ofConstruct 7 7 ++
        [ FLoadRef 1 ] ++ ldInfo 3 ++ [ pushInfo
        , FLoadRef 1, FLoadRef 7, FLoadRef 8, applyRef
        ] ++ guard "b0g1" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ FLoadWord 2, applyWord
        ] ++ guard "b0g2" ++
        [ FLoadRef 1 ] ++ bankRef0 ++
        [ applyVoid, FIReturn ]
      straightShared =
        [FLabel "b0", FLoadRef 1, popR, FPop] ++ drop 13 forceShared
      workerFormal2 = FinishedMethod
        vIdent owner "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2
        [worker3 { miFormalArity = 2 }]
        [FLabel "w", FLdcInt 1, FIReturn]
  assert "saved REF force carry validates the shared-empty force shape"
    (run forceShared 9 == Right ())
  assert "saved REF force carry validates the shared-empty straight-line shape"
    (run straightShared 9 == Right ())
  assert "saved REF force carry shared-empty reloaded from another local refuses"
    (isLeft (run (replaceAt 37 (FLoadRef 6) forceShared) 9))
  assert "saved REF force carry shared-empty with a forged intervening call refuses"
    (isLeft (run (take 27 forceShared ++ [papDesc] ++ drop 27 forceShared) 9))
  assert "saved REF force carry shared-empty without the atom unbox refuses"
    (isLeft (run (take 20 forceShared ++ drop 22 forceShared) 9))
  assert "saved REF force carry shared-empty feeding a different action refuses"
    (isLeft (run (replaceAt 36 (FLoadRef 4) forceShared) 9))
  assert "saved REF force carry shared-empty with a non-tv ref operand refuses"
    (isLeft (run (replaceAt 37 (FLoadWord 2) forceShared) 9))
  assert "saved REF force carry shared-empty with a mismatched worker formal refuses"
    (isLeft (let m = method forceShared 9
             in validateFinishedMethod provided labelMap [workerFormal2, m] m))
  assert "saved REF force carry shared-empty with tv aliased onto the word second half refuses"
    (run (replaceOp (FStoreRef 8) (FStoreRef 3) (replaceOp (FLoadRef 8) (FLoadRef 3) forceShared)) 9
      == Left ("saved REF force carry tv aliases the unboxed word locals at method(hs/u/M.b0)"))
  assert "saved REF force carry shared-empty with tv aliased onto the action slot refuses"
    (isLeft (run (replaceOp (FStoreRef 8) (FStoreRef 7) (replaceOp (FLoadRef 8) (FLoadRef 7) forceShared)) 9))
  assert "saved REF force carry shared-empty with applyWord loading a different word local refuses"
    (run (replaceOp (FLoadWord 2) (FLoadWord 3) forceShared) 9
      == Left ("saved REF force carry applyWord does not reload the unboxed word local at method(hs/u/M.b0)"))
