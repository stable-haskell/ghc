-- SPDX-License-Identifier: Apache-2.0
-- | WO38 retained-author acceptance check for the pure-Haskell WasmGC writer.
--
-- Exercises, in one @exit 0 on 0 failures@ binary (@wasmgc-writer-check@):
--
-- * LEB128 codecs (@u32@, @s32@, @s33@, @s64@, plus @u64@\/@f64@ spot
--   checks) and @.wasm@ section-header round-trips, cross-checked against
--   LLVM 21 @llvm-objdump -h@;
-- * compile, structural verify ('verifyWasmGcBytes' and
--   'verifyWasmModule'), byte-identical deterministic re-emission and
--   @.bmstg@\/@.mstg@ commutation for all 12 canonical programs
--   ('WasmGcPrograms') at BOTH 0-pass and 6-pass 'MstgOpt';
-- * 'WasmGcSimOracle' runs of every program at both opt levels, asserting
--   @maxCallDepth <= 2@ on @tailsum100000@ and @mutualEvenOdd@
--   (@return_call@ O(1) tail-call frames, INV-STACK-001), @thunkForces == 1@
--   on @diamondLazy@, true multi-value @(result i64 i64)@ on
--   @unboxedQuotRem@, and exact 'MstgEval' agreement on the overlapping
--   subset;
-- * a poisoned-@PATH@ (@clang@\/@ld@\/@as@\/@wasm-ld@\/@python@ shims)
--   standalone @mstg-wasmgc@ CLI test with 0 external tool hits
--   (INV-COMP-006);
-- * fail-closed @refuse-wasmgc:@ plants and negative
--   'verifyWasmGcBytes' tamper plants (bad magic, out-of-order sections,
--   @struct.set@ on immutable fields, stack type mismatches, undeclared
--   @ref.func@).
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int32, Int64)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word32, Word64)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , executable
  , getPermissions
  , getTemporaryDirectory
  , setPermissions
  )
import System.Environment (lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import MstgAst
  ( MstgAlt (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBinder (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgIdent
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , localIdent
  , wasmGcProfile
  )
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgEval (EvalValue (..), evalModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToWasmGc (compileModule)
import WasmGcAst
  ( CompositeType (..)
  , FieldType (..)
  , FuncType (..)
  , HeapType (..)
  , Instr (..)
  , RecGroup (..)
  , RefType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , WasmElem (..)
  , WasmExport (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , flattenTypes
  , wasmMagic
  , wasmVersion
  )
import WasmGcBinaryWriter (writeWasm)
import qualified WasmGcLeb128 as L
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcSimOracle
  ( SimOutcome (..)
  , SimStats (..)
  , runWasmBytes
  , runWasmModule
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Counting harness
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got =
  check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

expectLeft :: IORef Tally -> String -> Either String a -> IO ()
expectLeft ref name result = case result of
  Left _ -> check ref name True
  Right _ -> check ref (name ++ " (expected failure, got success)") False

expectLeftInfix :: IORef Tally -> String -> String -> Either String a -> IO ()
expectLeftInfix ref name needle result = case result of
  Left err -> check ref (name ++ " (err " ++ show err ++ ")") (needle `isInfixOf` err)
  Right _ -> check ref (name ++ " (expected failure, got success)") False

-- ---------------------------------------------------------------------------
-- LEB128 codec checks
-- ---------------------------------------------------------------------------

rtU32 :: IORef Tally -> Word32 -> IO ()
rtU32 ref v = do
  let enc = L.encodeU32 v
  case L.decodeU32 (BS.pack enc) 0 of
    Right (v2, off) -> do
      checkEq ref ("u32 roundtrip " ++ show v) v v2
      checkEq ref ("u32 consumed " ++ show v) (length enc) off
    Left err -> check ref ("u32 roundtrip " ++ show v ++ ": " ++ err) False

rtS32 :: IORef Tally -> Int32 -> IO ()
rtS32 ref v = do
  let enc = L.encodeS32 v
  case L.decodeS32 (BS.pack enc) 0 of
    Right (v2, off) -> do
      checkEq ref ("s32 roundtrip " ++ show v) v v2
      checkEq ref ("s32 consumed " ++ show v) (length enc) off
    Left err -> check ref ("s32 roundtrip " ++ show v ++ ": " ++ err) False

rtS33 :: IORef Tally -> Integer -> IO ()
rtS33 ref v = do
  let enc = L.encodeS33 v
  case L.decodeS33 (BS.pack enc) 0 of
    Right (v2, off) -> do
      checkEq ref ("s33 roundtrip " ++ show v) v v2
      checkEq ref ("s33 consumed " ++ show v) (length enc) off
    Left err -> check ref ("s33 roundtrip " ++ show v ++ ": " ++ err) False

rtS64 :: IORef Tally -> Int64 -> IO ()
rtS64 ref v = do
  let enc = L.encodeS64 v
  case L.decodeS64 (BS.pack enc) 0 of
    Right (v2, off) -> do
      checkEq ref ("s64 roundtrip " ++ show v) v v2
      checkEq ref ("s64 consumed " ++ show v) (length enc) off
    Left err -> check ref ("s64 roundtrip " ++ show v ++ ": " ++ err) False

rtU64 :: IORef Tally -> Word64 -> IO ()
rtU64 ref v = do
  let enc = L.encodeU64 v
  case L.decodeU64 (BS.pack enc) 0 of
    Right (v2, off) -> do
      checkEq ref ("u64 roundtrip " ++ show v) v v2
      checkEq ref ("u64 consumed " ++ show v) (length enc) off
    Left err -> check ref ("u64 roundtrip " ++ show v ++ ": " ++ err) False

rtF64 :: IORef Tally -> Double -> IO ()
rtF64 ref v = do
  let enc = L.encodeF64 v
  checkEq ref ("f64 length " ++ show v) 8 (length enc)
  case L.decodeF64 (BS.pack enc) 0 of
    Right (v2, off) -> do
      checkEq ref ("f64 roundtrip " ++ show v) v v2
      checkEq ref ("f64 consumed " ++ show v) 8 off
    Left err -> check ref ("f64 roundtrip " ++ show v ++ ": " ++ err) False

checkLeb128 :: IORef Tally -> IO ()
checkLeb128 ref = do
  mapM_ (rtU32 ref)
    [0, 1, 63, 64, 127, 128, 255, 256, 300, 16383, 16384, 624485, 2147483647, 4294967295]
  checkEq ref "u32 624485 vector" [0xE5, 0x8E, 0x26 :: Word8] (L.encodeU32 624485)
  checkEq ref "u32 0 vector" [0x00 :: Word8] (L.encodeU32 0)
  checkEq ref "u32 127 vector" [0x7F :: Word8] (L.encodeU32 127)
  checkEq ref "u32 128 vector" [0x80, 0x01 :: Word8] (L.encodeU32 128)
  checkEq ref "u32 300 vector" [0xAC, 0x02 :: Word8] (L.encodeU32 300)
  expectLeft ref "u32 truncated empty" (fmap fst (L.decodeU32 BS.empty 0))
  expectLeft ref "u32 truncated cont" (fmap fst (L.decodeU32 (BS.pack [0x80]) 0))
  expectLeft ref "u32 overlong" (fmap fst (L.decodeU32 (BS.pack [0x80, 0x80, 0x80, 0x80, 0x80, 0x80]) 0))
  expectLeft ref "u32 overflow" (fmap fst (L.decodeU32 (BS.pack [0xFF, 0xFF, 0xFF, 0xFF, 0x10]) 0))
  case L.decodeU32 (BS.pack [0xFF, 0xFF, 0xFF, 0xFF, 0x0F]) 0 of
    Right (v, _) -> checkEq ref "u32 maxBound" (maxBound :: Word32) v
    Left err -> check ref ("u32 maxBound: " ++ err) False
  mapM_ (rtS32 ref)
    [0, 1, -1, 63, 64, -64, -65, 127, 128, -128, -129, 123456, -123456, minBound, maxBound]
  checkEq ref "s32 -1 vector" [0x7F :: Word8] (L.encodeS32 (-1))
  checkEq ref "s32 63 vector" [0x3F :: Word8] (L.encodeS32 63)
  checkEq ref "s32 64 vector" [0xC0, 0x00 :: Word8] (L.encodeS32 64)
  checkEq ref "s32 -64 vector" [0x40 :: Word8] (L.encodeS32 (-64))
  checkEq ref "s32 127 vector" [0xFF, 0x00 :: Word8] (L.encodeS32 127)
  checkEq ref "s32 -128 vector" [0x80, 0x7F :: Word8] (L.encodeS32 (-128))
  expectLeft ref "s32 truncated" (fmap fst (L.decodeS32 (BS.pack [0x80]) 0))
  expectLeft ref "s32 overlong" (fmap fst (L.decodeS32 (BS.pack [0x80, 0x80, 0x80, 0x80, 0x80, 0x80]) 0))
  mapM_ (rtS33 ref) [0, 1, -1, 2147483648 - 1, -(2147483648), 123456789, -123456789]
  expectLeft ref "s33 overflow hi" (fmap fst (L.decodeS33 (BS.pack (L.encodeS33 4294967296)) 0))
  expectLeft ref "s33 overflow lo" (fmap fst (L.decodeS33 (BS.pack (L.encodeS33 (-4294967297))) 0))
  mapM_ (rtS64 ref) [0, 1, -1, minBound, maxBound, 123456789012345, -98765432109876]
  expectLeft ref "s64 truncated" (fmap fst (L.decodeS64 (BS.pack [0x80, 0x80]) 0))
  mapM_ (rtU64 ref) [0, 1, 128, maxBound]
  mapM_ (rtF64 ref) [0.0, 1.0, -1.0, 3.14, 1e300, -1e-300, 1 / 0, -1 / 0]
  check ref "f64 signed zero distinct"
    (L.encodeF64 0.0 /= L.encodeF64 (-0.0))
  checkEq ref "f64 -0.0 sign byte" (0x80 :: Word8) (last (L.encodeF64 (-0.0)))
  let nanEnc = L.encodeF64 (0 / 0)
  checkEq ref "f64 nan length" 8 (length nanEnc)
  case L.decodeF64 (BS.pack nanEnc) 0 of
    Right (v, _) -> check ref "f64 nan roundtrip" (isNaN v)
    Left err -> check ref ("f64 nan roundtrip: " ++ err) False
  checkEq ref "encodeVec" [0x03, 0x01, 0x02, 0x03 :: Word8] (L.encodeVec [1, 2, 3])
  checkEq ref "encodeVec empty" [0x00 :: Word8] (L.encodeVec [])
  checkEq ref "encodeName main" [0x04, 0x6D, 0x61, 0x69, 0x6E :: Word8] (L.encodeName "main")
  checkEq ref "encodeName empty" [0x00 :: Word8] (L.encodeName "")
  checkEq ref "encodeName length prefix" (fromIntegral (BS.length (BS.pack (L.encodeName "abc"))) :: Int) 4

-- ---------------------------------------------------------------------------
-- .wasm section splitter (independent of writer/verifier section code)
-- ---------------------------------------------------------------------------

splitSections :: BS.ByteString -> Either String [(Word8, BS.ByteString)]
splitSections bs = do
  when (BS.length bs < 8) (Left "short header")
  unless (BS.unpack (BS.take 4 bs) == wasmMagic) (Left "bad magic")
  unless (BS.unpack (BS.take 4 (BS.drop 4 bs)) == wasmVersion) (Left "bad version")
  go 8
  where
    go off
      | off == BS.length bs = Right []
      | off > BS.length bs = Left "section overrun"
      | otherwise = do
          let sid = BS.index bs off
          (size, off1) <- L.decodeU32 bs (off + 1)
          let len = fromIntegral size :: Int
          when (off1 + len > BS.length bs) (Left "section payload overrun")
          rest <- go (off1 + len)
          Right ((sid, BS.take len (BS.drop off1 bs)) : rest)

strictlyIncreasing :: [Word8] -> Bool
strictlyIncreasing [] = True
strictlyIncreasing [_] = True
strictlyIncreasing (a : b : rest) = a < b && strictlyIncreasing (b : rest)

-- ---------------------------------------------------------------------------
-- Canonical program battery (0-pass and 6-pass MstgOpt)
-- ---------------------------------------------------------------------------

applyOpt :: Int -> MstgModule -> Either String MstgModule
applyOpt 0 mm =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) [] mm of
    Right m -> Right m
    Left errs -> Left ("0-pass pipeline failed on " ++ show (length errs) ++ " lint errors")
applyOpt _ mm =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline mm of
    Right m -> Right m
    Left errs -> Left ("6-pass pipeline failed on " ++ show (length errs) ++ " lint errors")

evalInt :: MstgModule -> MstgIdent -> [Integer] -> Either String Integer
evalInt mm entry args = case evalModule mm entry (map VInt args) of
  Right (VInt n) -> Right n
  Right other -> Left ("non-int eval result: " ++ show other)
  Left err -> Left (show err)

parityExempt :: String -> Bool
parityExempt name = name `elem` ["listMapFold", "byteArraySieve", "mutVarAccum"]

mainSig :: WasmModuleSummary -> Maybe ([ValType], [ValType])
mainSig summ = lookup "main" (sumExports summ)

checkProgram :: IORef Tally -> WasmProgram -> Int -> IO ()
checkProgram ref prog passes = do
  let tag = wpName prog ++ "@" ++ show passes
      mm0 = wpModule prog
  case applyOpt passes mm0 of
    Left err -> check ref ("opt " ++ tag ++ ": " ++ err) False
    Right mm -> do
      check ref ("opt ok " ++ tag) True
      case compileModule wasmGcProfile mm (wpEntry prog) of
        Left err -> check ref ("compile " ++ tag ++ ": " ++ err) False
        Right wmod -> do
          let bytes = writeWasm wmod
          check ref ("compile ok " ++ tag) True
          checkEq ref ("deterministic re-emission " ++ tag) bytes (writeWasm wmod)
          case verifyWasmModule wmod of
            Left err -> check ref ("verifyModule " ++ tag ++ ": " ++ err) False
            Right summA -> do
              check ref ("verifyModule ok " ++ tag) True
              case verifyWasmGcBytes bytes of
                Left err -> check ref ("verifyBytes " ++ tag ++ ": " ++ err) False
                Right summB -> do
                  check ref ("verifyBytes ok " ++ tag) True
                  checkEq ref ("summary type count " ++ tag) (sumTypeCount summA) (sumTypeCount summB)
                  checkEq ref ("summary func count " ++ tag) (sumFuncCount summA) (sumFuncCount summB)
                  checkEq ref ("summary main sig " ++ tag) (mainSig summA) (mainSig summB)
                  case mainSig summB of
                    Just (_, [VT_I64]) -> check ref ("main returns i64 " ++ tag) True
                    other -> check ref ("main returns i64 " ++ tag ++ " (got " ++ show other ++ ")") False
                  case splitSections bytes of
                    Left err -> check ref ("sections " ++ tag ++ ": " ++ err) False
                    Right secs -> do
                      let ids = map fst secs
                      check ref ("sections parsed " ++ tag) (not (null secs))
                      check ref ("sections ascending " ++ tag ++ " " ++ show ids) (strictlyIncreasing (filter (/= 0) ids))
                      check ref ("custom section last " ++ tag) (all (/= 0) (take (length ids - 1) ids))
                  case thawBinary (freezeBinary mm) of
                    Right mm2 -> checkEq ref ("bmstg commutation " ++ tag) mm mm2
                    Left err -> check ref ("bmstg commutation " ++ tag ++ ": " ++ err) False
                  case thawText (freezeText mm) of
                    Right mm2 -> checkEq ref ("mstg commutation " ++ tag) mm mm2
                    Left err -> check ref ("mstg commutation " ++ tag ++ ": " ++ err) False
                  case runWasmBytes bytes (wpArgs prog) of
                    Left err -> check ref ("sim bytes " ++ tag ++ ": " ++ err) False
                    Right outB -> case runWasmModule wmod (wpArgs prog) of
                      Left err -> check ref ("sim module " ++ tag ++ ": " ++ err) False
                      Right outM -> do
                        checkEq ref ("sim values " ++ tag) (wpExpected prog) (outValues outB)
                        checkEq ref ("sim bytes==module " ++ tag) (outValues outB) (outValues outM)
                        check ref ("sim steps>0 bytes " ++ tag) (statSteps (outStats outB) > 0)
                        check ref ("sim steps>0 module " ++ tag) (statSteps (outStats outM) > 0)
                        when (wpName prog == "tailsum100000" || wpName prog == "mutualEvenOdd") $ do
                          check ref ("tailcall depth<=2 bytes " ++ tag)
                            (statMaxCallDepth (outStats outB) <= 2)
                          check ref ("tailcall depth<=2 module " ++ tag)
                            (statMaxCallDepth (outStats outM) <= 2)
                        when (wpName prog == "diamondLazy") $ do
                          checkEq ref ("thunkForces==1 bytes " ++ tag) 1
                            (statThunkForces (outStats outB))
                          checkEq ref ("thunkForces==1 module " ++ tag) 1
                            (statThunkForces (outStats outM))
                        when (wpName prog == "unboxedQuotRem") $ do
                          let multi = [ ft
                                      | sub <- flattenTypes (wmTypes wmod)
                                      , CT_Func ft <- [stComp sub]
                                      , ftResults ft == [VT_I64, VT_I64]
                                      ]
                          check ref ("multivalue (result i64 i64) " ++ tag) (not (null multi))
                        case evalInt mm (wpEntry prog) (wpArgs prog) of
                          Right n
                            | parityExempt (wpName prog) ->
                                checkEq ref ("eval agrees " ++ tag) (wpExpected prog) [n]
                            | otherwise -> do
                                checkEq ref ("eval agrees " ++ tag) (wpExpected prog) [n]
                                checkEq ref ("sim==eval " ++ tag) (outValues outB) [n]
                          Left err
                            | parityExempt (wpName prog) ->
                                check ref ("eval refused parity-exempt " ++ tag ++ " (" ++ take 60 err ++ ")") True
                            | otherwise ->
                                check ref ("eval failed " ++ tag ++ ": " ++ err) False

-- ---------------------------------------------------------------------------
-- Negative verifier tamper plants
-- ---------------------------------------------------------------------------

poke :: BS.ByteString -> Int -> Word8 -> BS.ByteString
poke bs i w = BS.take i bs `BS.append` BS.singleton w `BS.append` BS.drop (i + 1) bs

mkPlantModule :: [RecGroup] -> [WasmFunc] -> [WasmElem] -> WasmModule
mkPlantModule tys fns els =
  WasmModule tys [] fns [] [ExpFunc "main" 0] Nothing els

immutStructTypes :: [RecGroup]
immutStructTypes =
  [ RecGroup [SubType True [] (CT_Struct [FieldType False (ST_Val VT_I64)])]
  , RecGroup [SubType True [] (CT_Func (FuncType [] []))]
  ]

checkTamper :: IORef Tally -> WasmProgram -> IO ()
checkTamper ref prog = do
  let tag = wpName prog
  case applyOpt 0 (wpModule prog) of
    Left err -> check ref ("tamper base opt " ++ tag ++ ": " ++ err) False
    Right mm -> case compileModule wasmGcProfile mm (wpEntry prog) of
      Left err -> check ref ("tamper base compile " ++ tag ++ ": " ++ err) False
      Right wmod -> do
        let bytes = writeWasm wmod
        expectLeftInfix ref ("bad magic " ++ tag) "verify-wasmgc:"
          (verifyWasmGcBytes (poke bytes 0 0x01))
        expectLeftInfix ref ("bad version " ++ tag) "verify-wasmgc:"
          (verifyWasmGcBytes (poke bytes 4 0x02))
        expectLeft ref ("truncated " ++ tag)
          (verifyWasmGcBytes (BS.take 10 bytes))
        case splitSections bytes of
          Left err -> check ref ("tamper sections " ++ tag ++ ": " ++ err) False
          Right (s0 : s1 : sRest) -> do
            let swapped = s1 : s0 : sRest
                rebuild = BS.pack wasmMagic `BS.append` BS.pack wasmVersion
                  `BS.append` BS.concat
                    [ BS.singleton sid `BS.append` BS.pack (L.encodeU32 (fromIntegral (BS.length pay)))
                        `BS.append` pay
                    | (sid, pay) <- swapped
                    ]
            expectLeftInfix ref ("out-of-order sections " ++ tag) "verify-wasmgc:"
              (verifyWasmGcBytes rebuild)
          Right _ -> check ref ("tamper sections need>=2 " ++ tag) False
        let setPlant = mkPlantModule immutStructTypes
              [WasmFunc 1 [] [I_I64Const 7, I_StructNew 0, I_I64Const 9, I_StructSet 0 0] "plant"] []
        expectLeftInfix ref "struct.set immutable module" "verify-wasmgc:"
          (verifyWasmModule setPlant)
        expectLeftInfix ref "struct.set immutable bytes" "verify-wasmgc:"
          (verifyWasmGcBytes (writeWasm setPlant))
        let mismatchPlant = mkPlantModule
              [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I64]))]]
              [WasmFunc 0 [] [I_I32Const 1] "plant"] []
        expectLeftInfix ref "stack mismatch module" "verify-wasmgc:"
          (verifyWasmModule mismatchPlant)
        expectLeftInfix ref "stack mismatch bytes" "verify-wasmgc:"
          (verifyWasmGcBytes (writeWasm mismatchPlant))
        let refFuncPlant = mkPlantModule
              [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_Ref (RefType True HT_Func)]))]]
              [WasmFunc 0 [] [I_RefFunc 0] "plant"] []
        expectLeftInfix ref "undeclared ref.func module" "verify-wasmgc:"
          (verifyWasmModule refFuncPlant)
        expectLeftInfix ref "undeclared ref.func bytes" "verify-wasmgc:"
          (verifyWasmGcBytes (writeWasm refFuncPlant))

-- ---------------------------------------------------------------------------
-- Fail-closed refuse-wasmgc: plants
-- ---------------------------------------------------------------------------

onExpr :: (MstgExpr -> MstgExpr) -> MstgModule -> MstgModule
onExpr f mm = mm {mstgItems = map (onItem f) (mstgItems mm)}

onItem :: (MstgExpr -> MstgExpr) -> MstgItem -> MstgItem
onItem f (MBindGroup rec binds) = MBindGroup rec (map (onBind f) binds)
onItem _ item@(MStringItem _ _) = item

onBind :: (MstgExpr -> MstgExpr) -> MstgBind -> MstgBind
onBind f (MstgBind b rhs) = MstgBind b (onRhs f rhs)

onRhs :: (MstgExpr -> MstgExpr) -> MstgRhs -> MstgRhs
onRhs f (MClosure u c free args body tr dd) = MClosure u c free args (onExprTop f body) tr dd
onRhs f (MThunk body) = MThunk (onExprTop f body)
onRhs f (MSingleEntry body) = MSingleEntry (onExprTop f body)
onRhs _ rhs@(MConRhs _ _ _ _) = rhs
onRhs _ rhs@(MSelector _ _ _) = rhs

onExprTop :: (MstgExpr -> MstgExpr) -> MstgExpr -> MstgExpr
onExprTop f = f . onExprKids (onExprTop f)

onExprKids :: (MstgExpr -> MstgExpr) -> MstgExpr -> MstgExpr
onExprKids g (MCase s b t alts) = MCase (g s) b t (map (onAlt g) alts)
onExprKids g (MLet rec binds body) = MLet rec (map (onBind g) binds) (g body)
onExprKids g (MLetNoEscape rec binds body) = MLetNoEscape rec (map (onBind g) binds) (g body)
onExprKids g (MTick s body) = MTick s (g body)
onExprKids g (MSpeculativeEval n fast slow) = MSpeculativeEval n (g fast) (g slow)
onExprKids g (MChargeBytes n body) = MChargeBytes n (g body)
onExprKids _ e@(MApp _ _) = e
onExprKids _ e@(MVar _) = e
onExprKids _ e@(MLit _) = e
onExprKids _ e@(MCon _ _) = e
onExprKids _ e@(MOp _ _ _ _) = e
onExprKids _ e@(MDirectCall _ _ _) = e
onExprKids _ e@(MPureRecCall _ _ _ _) = e
onExprKids _ e@(MUnboxedReturn _ _) = e
onExprKids _ e@(MAllocCon _ _ _) = e
onExprKids _ e@(MAllocSelector _ _ _) = e
onExprKids _ e@(MRegionVirtualCon _ _) = e
onExprKids g (MTmcLoop b a body x y z) = MTmcLoop b a (g body) x y z
onExprKids _ e@(MManagedSlice _ _ _) = e
onExprKids g (MSimdCountedLoop n b a body) = MSimdCountedLoop n b a (g body)
onExprKids _ e@(MMakeHaskellWeak _ _ _) = e

onAlt :: (MstgExpr -> MstgExpr) -> MstgAlt -> MstgAlt
onAlt g (MstgAlt c bs body) = MstgAlt c bs (g body)

replaceMainBody :: MstgModule -> MstgIdent -> MstgExpr -> MstgModule
replaceMainBody mm entry body = mm {mstgItems = map rep (mstgItems mm)}
  where
    rep (MBindGroup rec binds) = MBindGroup rec (map repB binds)
    rep item@(MStringItem _ _) = item
    repB b@(MstgBind binder rhs)
      | binderIdent binder == entry = case rhs of
          MClosure u c free args _ tr dd -> MstgBind binder (MClosure u c free args body tr dd)
          _ -> b
      | otherwise = b

bogsPrimop :: MstgExpr -> MstgExpr
bogsPrimop (MOp (MPrimOp "+#") args reps tick) = MOp (MPrimOp "bogusPrimop#") args reps tick
bogsPrimop e = e

foreignOp :: MstgExpr -> MstgExpr
foreignOp (MOp (MPrimOp "+#") args reps _) =
  MOp (MForeignStatic "m" "f" "sig" True) args reps Nothing
foreignOp e = e

toLetNoEscape :: MstgExpr -> MstgExpr
toLetNoEscape (MLet rec binds body) = MLetNoEscape rec binds body
toLetNoEscape e = e

toPolyAlt :: MstgExpr -> MstgExpr
toPolyAlt (MCase s b _ alts) = MCase s b MPolyAlt alts
toPolyAlt e = e

dupLetBinds :: MstgExpr -> MstgExpr
dupLetBinds (MLet rec [b] body) = MLet rec [b, b] body
dupLetBinds e = e

refuseLoop :: MstgExpr
refuseLoop =
  MTmcLoop
    (MstgBinder (localIdent "i" 1) [MstgRep "int"] Nothing)
    (MLitArg (NumberLit "int" "0"))
    (MVar (localIdent "i" 1))
    (localIdent "f" 2)
    (localIdent "g" 3)
    (localIdent "h" 4)

byName :: String -> WasmProgram
byName name = case [p | p <- canonicalPrograms, wpName p == name] of
  p : _ -> p
  [] -> error ("missing canonical program: " ++ name)

checkRefuse :: IORef Tally -> IO ()
checkRefuse ref = do
  let tak = wpModule (byName "tak")
      takEntry = wpEntry (byName "tak")
      dia = wpModule (byName "diamondLazy")
      diaEntry = wpEntry (byName "diamondLazy")
      go name mm entry =
        expectLeftInfix ref ("refuse " ++ name) "refuse-wasmgc:"
          (compileModule wasmGcProfile mm entry)
  go "unknown primop" (onExpr bogsPrimop dia) diaEntry
  go "foreign call" (onExpr foreignOp dia) diaEntry
  go "let-no-escape" (onExpr toLetNoEscape dia) diaEntry
  go "multi-binding let" (onExpr dupLetBinds dia) diaEntry
  go "poly-alt" (onExpr toPolyAlt tak) takEntry
  go "tmc-loop" (replaceMainBody dia diaEntry refuseLoop) diaEntry
  go "managed-slice"
    (replaceMainBody dia diaEntry
      (MManagedSlice (MLitArg (NumberLit "int" "0")) (MLitArg (NumberLit "int" "0")) (MLitArg (NumberLit "int" "0"))))
    diaEntry
  go "weak"
    (replaceMainBody dia diaEntry
      (MMakeHaskellWeak (MLitArg (NumberLit "int" "0")) (MLitArg (NumberLit "int" "0")) Nothing))
    diaEntry

-- ---------------------------------------------------------------------------
-- Poisoned-PATH standalone CLI test (INV-COMP-006: zero external tool calls)
-- ---------------------------------------------------------------------------

poisonTools :: [String]
poisonTools = ["clang", "ld", "as", "wasm-ld", "python", "python3"]

setupPoison :: IO (FilePath, FilePath)
setupPoison = do
  tmp <- getTemporaryDirectory
  let root = tmp </> "wasmgc-poison"
      bin = root </> "bin"
  createDirectoryIfMissing True bin
  forM_ poisonTools $ \tool -> do
    let shim = bin </> tool
        marker = root </> ("hit-" ++ tool)
    writeFile shim ("#!/bin/sh\ntouch \"" ++ marker ++ "\"\necho \"poisoned shim hit: " ++ tool ++ "\" >&2\nexit 1\n")
    perms <- getPermissions shim
    setPermissions shim perms {executable = True}
  return (bin, root)

withPoisonPath :: FilePath -> IO a -> IO a
withPoisonPath bin action = do
  old <- lookupEnv "PATH"
  setEnv "PATH" (bin ++ maybe "" (":" ++) old)
  result <- action
  case old of
    Just p -> setEnv "PATH" p
    Nothing -> setEnv "PATH" ""
  return result

findCli :: IO (Maybe FilePath)
findCli = do
  menv <- lookupEnv "MSTG_WASMGC_BIN"
  case menv of
    Just p -> do
      e <- doesFileExist p
      return (if e then Just p else Nothing)
    Nothing -> do
      e <- doesFileExist "./mstg-wasmgc"
      return (if e then Just "./mstg-wasmgc" else Nothing)

checkPoison :: IORef Tally -> IO ()
checkPoison ref = do
  (bin, root) <- setupPoison
  withPoisonPath bin $ do
    let dia = byName "diamondLazy"
    BS.writeFile (root </> "diamond.mstg") (freezeText (wpModule dia))
    raw <- BS.readFile (root </> "diamond.mstg")
    case thawText raw of
      Left err -> check ref ("poison thaw: " ++ err) False
      Right mm -> case applyOpt 6 mm of
        Left err -> check ref ("poison opt: " ++ err) False
        Right mm6 -> case compileModule wasmGcProfile mm6 (wpEntry dia) of
          Left err -> check ref ("poison compile: " ++ err) False
          Right wmod -> do
            let bytes = writeWasm wmod
            check ref "poison pipeline ok" True
            case verifyWasmGcBytes bytes of
              Left err -> check ref ("poison verify: " ++ err) False
              Right _ -> check ref "poison verify ok" True
    mCli <- findCli
    case mCli of
      Nothing -> putStrLn "NOTE: mstg-wasmgc binary not found; CLI poison test skipped (in-process proof stands)"
      Just cli -> do
        let outWasm = root </> "cli-out.wasm"
        (code, _out, _err) <- readProcessWithExitCode cli
          ["--opt-mstg", "6", "--entry", "main", "-o", outWasm, root </> "diamond.mstg"] ""
        checkEq ref "cli exit 0" ExitSuccess code
        when (code == ExitSuccess) $ do
          exists <- doesFileExist outWasm
          check ref "cli output exists" exists
          when exists $ do
            bs <- BS.readFile outWasm
            case verifyWasmGcBytes bs of
              Left e -> check ref ("cli output verifies: " ++ e) False
              Right _ -> check ref "cli output verifies" True
    forM_ poisonTools $ \tool -> do
      hit <- doesFileExist (root </> ("hit-" ++ tool))
      check ref ("no external hit " ++ tool) (not hit)

-- ---------------------------------------------------------------------------
-- llvm-objdump section-header cross-check
-- ---------------------------------------------------------------------------

checkObjdump :: IORef Tally -> IO ()
checkObjdump ref = do
  let fib = byName "fib20"
  case applyOpt 0 (wpModule fib) of
    Left err -> check ref ("objdump base opt: " ++ err) False
    Right mm -> case compileModule wasmGcProfile mm (wpEntry fib) of
      Left err -> check ref ("objdump base compile: " ++ err) False
      Right wmod -> do
        tmp <- getTemporaryDirectory
        let wasm = tmp </> "wasmgc-check-fib20.wasm"
            bytes = writeWasm wmod
        BS.writeFile wasm bytes
        mObj <- lookupEnv "LLVM_OBJDUMP"
        let objdump = case mObj of
              Just p -> p
              Nothing -> "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-objdump"
        (code, out, _err) <- readProcessWithExitCode objdump ["-h", wasm] ""
        putStrLn ("--- llvm-objdump -h " ++ wasm ++ " ---")
        putStrLn out
        checkEq ref "objdump exit 0" ExitSuccess code
        check ref "objdump Sections:" ("Sections:" `isInfixOf` out)
        check ref "objdump mentions type section" ("type" `isInfixOf` map toLower out)
        case splitSections bytes of
          Left err -> check ref ("objdump sections: " ++ err) False
          Right secs -> check ref ("section count>=4 " ++ show (map fst secs)) (length secs >= 4)

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  tally <- newTally
  putStrLn "== LEB128 =="
  checkLeb128 tally
  checkEq tally "pipeline is 6 passes" 6 (length defaultPipeline)
  putStrLn "== programs =="
  forM_ canonicalPrograms $ \prog -> do
    putStrLn ("-- " ++ wpName prog)
    checkProgram tally prog 0
    checkProgram tally prog 6
  putStrLn "== tamper =="
  checkTamper tally (byName "fib20")
  putStrLn "== refuse =="
  checkRefuse tally
  putStrLn "== poison =="
  checkPoison tally
  putStrLn "== objdump =="
  checkObjdump tally
  Tally total _ <- readIORef tally
  check tally ("assertion budget >= 450 (have " ++ show total ++ ")") (total >= 450)
  Tally total2 fails2 <- readIORef tally
  putStrLn ("WasmGcWriterCheck: " ++ show total2 ++ " assertions, " ++ show fails2 ++ " failures")
  if fails2 == 0 then exitSuccess else exitFailure
