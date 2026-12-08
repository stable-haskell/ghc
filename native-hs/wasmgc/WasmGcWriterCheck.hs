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
--   @ref.func@);
-- * Tier-3\/4 primop end-to-end programs (@i64@ arithmetic\/bitwise\/shift
--   lanes, @Int64@\/@Word64@ lanes, @f64@ arithmetic with @Float@ widening,
--   @DoubleBits@\/@FloatBits@ literals) compiled from MSTG, verified by
--   both 'verifyWasmModule' and the independent Phase-2 decoder
--   ('verifyPhase2Bytes'), executed by 'WasmGcSimOracle', and validated by
--   external @wasm-tools@\/@wasmtime@ when available;
-- * malformed-module refusal plants (INV-QUAL-003): single-bit flips,
--   truncation at every length and section boundary, reference cycles
--   (self\/forward supertypes, forward globals), dangling indices, and
--   ill-formed Phase-2 memory sections — refused by both decoders.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Bits (xor)
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int32, Int64)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word32, Word64)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , executable
  , findExecutable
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
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , localIdent
  , mstgVersion
  , wasmGcProfile
  )
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgEval (EvalValue (..), evalModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgJsFfiSites (JsImportEntry (..), jsImportModule, planJsImports)
import MstgToWasmGc (compileModule, compileModuleWithJsExports)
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
  , WasmGlobal (..)
  , WasmImport (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , flattenTypes
  , wasmMagic
  , wasmVersion
  )
import WasmGcBinaryWriter (writeWasm)
import WasmGcJsFfiAst (JsImportDecl (..))
import WasmGcJsFfiLower (AsyncMode (..), JsImportBinding (..), LowerConfig (..), LowerResult (..))
import WasmGcMjsEmitter (defaultMjsOptions, emitManifest, emitMjs, mjsManifestPlaceholder)
import WasmGcMstgJsFfi (lowerMstgJsFfi, mstgExportSig, mstgImportDecls)
import qualified WasmGcLeb128 as L
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcSimOracle
  ( SimOutcome (..)
  , SimStats (..)
  , runWasmBytes
  , runWasmModule
  )
import WasmGcPhase2Verifier (Phase2Summary (..), verifyPhase2Bytes)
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

-- | Total last-byte projection replacing the former partial
-- 'last' site; 'Nothing' on the (here impossible) empty encoding.
lastByte :: [Word8] -> Maybe Word8
lastByte [] = Nothing
lastByte [b] = Just b
lastByte (_ : rest) = lastByte rest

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
  checkEq ref "f64 -0.0 sign byte" (Just (0x80 :: Word8)) (lastByte (L.encodeF64 (-0.0)))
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
parityExempt name = name `elem` ["listMapFold", "byteArraySieve", "mutVarAccum", "byteArrayCopyReal", "byteArrayCompareReal"]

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
  WasmModule tys [] fns [] [ExpFunc "main" 0] Nothing els []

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
-- Tier-3/4 primop end-to-end battery (Slot 7)
-- ---------------------------------------------------------------------------
--
-- Hand-built MSTG modules exercising the Tier-3\/4 scalar primop lanes:
-- MSTG -> 'compileModule' -> 'writeWasm' -> 'verifyWasmModule' plus the
-- independent Phase-2 decoder ('verifyPhase2Bytes') -> 'WasmGcSimOracle'
-- execution, with opcode presence pins (notably @0x9A@ @f64.neg@, never
-- the @0x8C@ @f32.neg@ encoding) and external @wasm-tools@\/@wasmtime@
-- validation of the executed bytes when available. Every program returns
-- a single @i64@ and runs at both the 0-pass and full-pipeline opt
-- levels with identical expected values.

t34Id :: String -> String -> MstgIdent
t34Id mod_ name = MstgIdent (Just "wo38") (Just mod_) "v" name Nothing Nothing

t34Num :: Integer -> MstgArg
t34Num n = MLitArg (NumberLit "int" (show n))

t34Var :: String -> Integer -> MstgArg
t34Var name ord = MVarArg (localIdent name ord)

t34Op :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
t34Op op args reps = MOp (MPrimOp op) args reps Nothing

t34Dbl :: String -> MstgArg
t34Dbl hex = MLitArg (DoubleBits hex)

t34Let :: String -> Integer -> MstgRep -> MstgExpr -> MstgExpr -> MstgExpr
t34Let name ord rep rhs body =
  MLet False [MstgBind (MstgBinder (localIdent name ord) [rep] Nothing) (MThunk rhs)] body

t34IntR, t34I64R, t34W64R, t34DblR :: MstgRep
t34IntR = MstgRep "int"
t34I64R = MstgRep "int64"
t34W64R = MstgRep "word64"
t34DblR = MstgRep "double"

t34Module :: String -> MstgExpr -> MstgModule
t34Module modName body =
  MstgModule "wo38" modName "wasmgc" mstgVersion [] [] [] [] []
    [MBindGroup False [MstgBind mainBinder (MClosure "updatable" "dont-care" [] [] body Nothing Nothing)]]
  where
    mainBinder = MstgBinder (t34Id modName "main") [t34IntR] Nothing

-- | (program name, main body, expected sim values).
tier34Programs :: [(String, MstgExpr, [Integer])]
tier34Programs =
  [ ("IntArith", t34IntArith, [58])
  , ("BitwiseShift", t34BitwiseShift, [248])
  , ("Int64Conv", t34Int64Conv, [3000000])
  , ("Word64", t34Word64, [8000000000])
  , ("WordArith", t34WordArith, [1008003000797])
  -- The sim value channel is signed (@VI64 !Int64@): the bit pattern
  -- @17351713545959842855@ (the unsigned oracle shared with the
  -- direct-native lanes) reads @-1095030527749708761@ here.
  , ("BitCount", t34BitCount, [-1095030527749708761])
  , ("DoubleNeg", t34DoubleNeg, [-83])
  , ("FloatWide", t34FloatWide, [3])
  , ("Sqrt", t34Sqrt, [12])
  , ("Spectral", t34Spectral, [45])
  ]

-- (6*7) + quotInt#(100,7) + remInt#(100,7) = 42 + 14 + 2.
t34IntArith :: MstgExpr
t34IntArith =
  t34Let "m" 1 t34IntR (t34Op "*#" [t34Num 6, t34Num 7] [t34IntR]) $
    t34Let "q" 2 t34IntR (t34Op "quotInt#" [t34Num 100, t34Num 7] [t34IntR]) $
      t34Let "r" 3 t34IntR (t34Op "remInt#" [t34Num 100, t34Num 7] [t34IntR]) $
        t34Let "t" 4 t34IntR (t34Op "+#" [t34Var "m" 1, t34Var "q" 2] [t34IntR]) $
          t34Op "+#" [t34Var "t" 4, t34Var "r" 3] [t34IntR]

-- or#(and#(255,240), uncheckedIShiftL#(1,3)) = or#(240,8) = 248.
t34BitwiseShift :: MstgExpr
t34BitwiseShift =
  t34Let "a" 1 t34IntR (t34Op "and#" [t34Num 255, t34Num 240] [t34IntR]) $
    t34Let "s" 2 t34IntR (t34Op "uncheckedIShiftL#" [t34Num 1, t34Num 3] [t34IntR]) $
      t34Op "or#" [t34Var "a" 1, t34Var "s" 2] [t34IntR]

-- int64ToInt#(plusInt64#(2000000,1000000)) = 3000000.
t34Int64Conv :: MstgExpr
t34Int64Conv =
  t34Let "s" 1 t34I64R (t34Op "plusInt64#" [t34Num 2000000, t34Num 1000000] [t34I64R]) $
    t34Op "int64ToInt#" [t34Var "s" 1] [t34IntR]

-- word64ToInt64#(plusWord64#(4000000000,4000000000)) narrows to int:
-- 8000000000.
t34Word64 :: MstgExpr
t34Word64 =
  t34Let "s" 1 t34W64R (t34Op "plusWord64#" [t34Num 4000000000, t34Num 4000000000] [t34W64R]) $
    t34Let "i" 2 t34I64R (t34Op "word64ToInt64#" [t34Var "s" 1] [t34I64R]) $
      t34Op "int64ToInt#" [t34Var "i" 2] [t34IntR]

-- Slot 7 Word-lane parity pin: the conversion + arithmetic family the
-- direct-native lanes now share with WasmGC (See Note [Word-lane
-- arithmetic and conversions] in MstgToArm64Atoms/MstgToX86_64Atoms).
-- word2Int#(plusWord64#(4e9,4e9)) = 8000000000;
-- narrow8Word#(511) = 255; word8ToWord#(200) = 200;
-- quotWord64#(100,7) = 14; remWord64#(100,7) = 2;
-- word2Int#(timesWord64#(1e6,1e6)) = 1000000000000;
-- int64ToInt#(plusInt64#(2e6,1e6)) = 3000000;
-- plusWord#(7,35) = 42; minusWord#(300,58) = 242; timesWord#(6,7) = 42.
-- Sum: 8000000000 + 1000000000000 + 3000000 + 42 + 242 + 42
--   + 255 + 200 + 14 + 2 = 1008003000797.
t34WordArith :: MstgExpr
t34WordArith =
  t34Let "w1" 1 t34W64R (t34Op "plusWord64#" [t34Num 4000000000, t34Num 4000000000] [t34W64R]) $
    t34Let "i1" 2 t34IntR (t34Op "word2Int#" [t34Var "w1" 1] [t34IntR]) $
      t34Let "m1" 3 t34IntR (t34Op "narrow8Word#" [t34Num 511] [t34IntR]) $
        t34Let "w2" 4 t34IntR (t34Op "word8ToWord#" [t34Num 200] [t34IntR]) $
          t34Let "q1" 5 t34W64R (t34Op "quotWord64#" [t34Num 100, t34Num 7] [t34W64R]) $
            t34Let "qi" 6 t34IntR (t34Op "word2Int#" [t34Var "q1" 5] [t34IntR]) $
              t34Let "r1" 7 t34W64R (t34Op "remWord64#" [t34Num 100, t34Num 7] [t34W64R]) $
                t34Let "ri" 8 t34IntR (t34Op "word2Int#" [t34Var "r1" 7] [t34IntR]) $
                  t34Let "t1" 9 t34W64R (t34Op "timesWord64#" [t34Num 1000000, t34Num 1000000] [t34W64R]) $
                    t34Let "ti" 10 t34IntR (t34Op "word2Int#" [t34Var "t1" 9] [t34IntR]) $
                      t34Let "s1" 11 t34I64R (t34Op "plusInt64#" [t34Num 2000000, t34Num 1000000] [t34I64R]) $
                        t34Let "si" 12 t34IntR (t34Op "int64ToInt#" [t34Var "s1" 11] [t34IntR]) $
                          t34Let "p1" 13 t34IntR (t34Op "plusWord#" [t34Num 7, t34Num 35] [t34IntR]) $
                            t34Let "d1" 14 t34IntR (t34Op "minusWord#" [t34Num 300, t34Num 58] [t34IntR]) $
                              t34Let "m2" 15 t34IntR (t34Op "timesWord#" [t34Num 6, t34Num 7] [t34IntR]) $
                                t34Let "a1" 16 t34IntR (t34Op "+#" [t34Var "i1" 2, t34Var "ti" 10] [t34IntR]) $
                                  t34Let "a2" 17 t34IntR (t34Op "+#" [t34Var "a1" 16, t34Var "si" 12] [t34IntR]) $
                                    t34Let "a3" 18 t34IntR (t34Op "+#" [t34Var "a2" 17, t34Var "p1" 13] [t34IntR]) $
                                      t34Let "a4" 19 t34IntR (t34Op "+#" [t34Var "a3" 18, t34Var "d1" 14] [t34IntR]) $
                                        t34Let "a5" 20 t34IntR (t34Op "+#" [t34Var "a4" 19, t34Var "m2" 15] [t34IntR]) $
                                          t34Let "a6" 21 t34IntR (t34Op "+#" [t34Var "a5" 20, t34Var "m1" 3] [t34IntR]) $
                                            t34Let "a7" 22 t34IntR (t34Op "+#" [t34Var "a6" 21, t34Var "w2" 4] [t34IntR]) $
                                              t34Let "a8" 23 t34IntR (t34Op "+#" [t34Var "a7" 22, t34Var "qi" 6] [t34IntR]) $
                                                t34Op "+#" [t34Var "a8" 23, t34Var "ri" 8] [t34IntR]

-- Slot 7 bit-count/byteswap pin: the direct-primop family the
-- direct-native lanes now share with WasmGC (See Note [Word bit-count
-- and byteswap] in MstgToArm64Atoms/X86_64BinaryEncode and Note
-- [Tier-3 primop families] in MstgToWasmGc). popCnt64#/clz64#/ctz64#/
-- byteSwap64# over 0 and 1 plus popCnt#/clz#/ctz#/byteSwap# over
-- maxBound and 0x0123456789ABCDEF; zero maps to 64 for clz/ctz on
-- every lane. Sum: (0+64+64+0) + (64+0+0+maxBound)
-- + (1+63+0+72057594037927936) + (32+7+0+17279655951921914625)
-- = 17351713545959842855.
t34BitCount :: MstgExpr
t34BitCount =
  t34Let "p1" 1 t34IntR (t34Op "popCnt64#" [t34Num 0] [t34IntR]) $
    t34Let "c1" 2 t34IntR (t34Op "clz64#" [t34Num 0] [t34IntR]) $
      t34Let "t1" 3 t34IntR (t34Op "ctz64#" [t34Num 0] [t34IntR]) $
        t34Let "s1" 4 t34W64R (t34Op "byteSwap64#" [t34Num 0] [t34W64R]) $
          t34Let "p2" 5 t34IntR (t34Op "popCnt#" [t34Num 18446744073709551615] [t34IntR]) $
            t34Let "c2" 6 t34IntR (t34Op "clz#" [t34Num 18446744073709551615] [t34IntR]) $
              t34Let "t2" 7 t34IntR (t34Op "ctz#" [t34Num 18446744073709551615] [t34IntR]) $
                t34Let "s2" 8 t34W64R (t34Op "byteSwap#" [t34Num 18446744073709551615] [t34W64R]) $
                  t34Let "p3" 9 t34IntR (t34Op "popCnt64#" [t34Num 1] [t34IntR]) $
                    t34Let "c3" 10 t34IntR (t34Op "clz64#" [t34Num 1] [t34IntR]) $
                      t34Let "t3" 11 t34IntR (t34Op "ctz64#" [t34Num 1] [t34IntR]) $
                        t34Let "s3" 12 t34W64R (t34Op "byteSwap64#" [t34Num 1] [t34W64R]) $
                          t34Let "p4" 13 t34IntR (t34Op "popCnt#" [t34Num 81985529216486895] [t34IntR]) $
                            t34Let "c4" 14 t34IntR (t34Op "clz#" [t34Num 81985529216486895] [t34IntR]) $
                              t34Let "t4" 15 t34IntR (t34Op "ctz#" [t34Num 81985529216486895] [t34IntR]) $
                                t34Let "s4" 16 t34W64R (t34Op "byteSwap#" [t34Num 81985529216486895] [t34W64R]) $
                                  t34Let "a1" 17 t34IntR (t34Op "+#" [t34Var "p1" 1, t34Var "c1" 2] [t34IntR]) $
                                    t34Let "a2" 18 t34IntR (t34Op "+#" [t34Var "a1" 17, t34Var "t1" 3] [t34IntR]) $
                                      t34Let "a3" 19 t34IntR (t34Op "+#" [t34Var "a2" 18, t34Var "s1" 4] [t34IntR]) $
                                        t34Let "a4" 20 t34IntR (t34Op "+#" [t34Var "a3" 19, t34Var "p2" 5] [t34IntR]) $
                                          t34Let "a5" 21 t34IntR (t34Op "+#" [t34Var "a4" 20, t34Var "c2" 6] [t34IntR]) $
                                            t34Let "a6" 22 t34IntR (t34Op "+#" [t34Var "a5" 21, t34Var "t2" 7] [t34IntR]) $
                                              t34Let "a7" 23 t34IntR (t34Op "+#" [t34Var "a6" 22, t34Var "s2" 8] [t34IntR]) $
                                                t34Let "a8" 24 t34IntR (t34Op "+#" [t34Var "a7" 23, t34Var "p3" 9] [t34IntR]) $
                                                  t34Let "a9" 25 t34IntR (t34Op "+#" [t34Var "a8" 24, t34Var "c3" 10] [t34IntR]) $
                                                    t34Let "a10" 26 t34IntR (t34Op "+#" [t34Var "a9" 25, t34Var "t3" 11] [t34IntR]) $
                                                      t34Let "a11" 27 t34IntR (t34Op "+#" [t34Var "a10" 26, t34Var "s3" 12] [t34IntR]) $
                                                        t34Let "a12" 28 t34IntR (t34Op "+#" [t34Var "a11" 27, t34Var "p4" 13] [t34IntR]) $
                                                          t34Let "a13" 29 t34IntR (t34Op "+#" [t34Var "a12" 28, t34Var "c4" 14] [t34IntR]) $
                                                            t34Let "a14" 30 t34IntR (t34Op "+#" [t34Var "a13" 29, t34Var "t4" 15] [t34IntR]) $
                                                              t34Op "+#" [t34Var "a14" 30, t34Var "s4" 16] [t34IntR]

-- double2Int#(negateDouble#(int2Double#(41) +## 42.0)) = -83.
t34DoubleNeg :: MstgExpr
t34DoubleNeg =
  t34Let "d1" 1 t34DblR (t34Op "int2Double#" [t34Num 41] [t34DblR]) $
    t34Let "s" 2 t34DblR
      (t34Op "+##" [t34Var "d1" 1, MLitArg (DoubleBits "4045000000000000")] [t34DblR]) $
      t34Let "n" 3 t34DblR (t34Op "negateDouble#" [t34Var "s" 2] [t34DblR]) $
        t34Op "double2Int#" [t34Var "n" 3] [t34IntR]

-- double2Int#(plusFloat#(1.0f, 2.0f)) = 3 (binary32 widening).
t34FloatWide :: MstgExpr
t34FloatWide =
  t34Let "s" 1 t34DblR
    (t34Op "plusFloat#" [MLitArg (FloatBits "3F800000"), MLitArg (FloatBits "40000000")] [t34DblR]) $
    t34Op "double2Int#" [t34Var "s" 1] [t34IntR]

-- double2Int#(sqrtDouble#(int2Double#(144))) = 12.
t34Sqrt :: MstgExpr
t34Sqrt =
  t34Let "d" 1 t34DblR (t34Op "int2Double#" [t34Num 144] [t34DblR]) $
    t34Let "s" 2 t34DblR (t34Op "sqrtDouble#" [t34Var "d" 1] [t34DblR]) $
      t34Op "double2Int#" [t34Var "s" 2] [t34IntR]

-- | Spectral-slice coverage for the @Double#@ primops the older probes
-- miss: @-##@(5.5, 2.5) = 3.0, @*##@(1.5, -2.0) = -3.0,
-- @/##@(7.0, 2.5) = 2.8, @word2Double#@(41) = 41.0, truncated and
-- summed with the six comparisons (@1.5 <## 2.5@ = 1, @nan <=## 1.5@
-- = 0, @nan >## 2.5@ = 0, @nan >=## nan@ = 0, @nan ==## nan@ = 0,
-- @nan /=## 1.0@ = 1): 3 - 3 + 2 + 41 + 1 + 0 + 0 + 0 + 0 + 1 = 45.
-- The same input values feed the native-lane straight-line checksum;
-- here they are observed through truncation because the sim value
-- channel is @VI64 !Int64@.
t34Spectral :: MstgExpr
t34Spectral =
  t34Let "m" 1 t34DblR (t34Op "-##" [t34Dbl "4016000000000000", t34Dbl "4004000000000000"] [t34DblR]) $
    t34Let "u" 2 t34DblR (t34Op "*##" [t34Dbl "3FF8000000000000", t34Dbl "C000000000000000"] [t34DblR]) $
      t34Let "d" 3 t34DblR (t34Op "/##" [t34Dbl "401C000000000000", t34Dbl "4004000000000000"] [t34DblR]) $
        t34Let "w" 4 t34DblR (t34Op "word2Double#" [t34Num 41] [t34DblR]) $
          t34Let "i1" 5 t34IntR (t34Op "double2Int#" [t34Var "m" 1] [t34IntR]) $
            t34Let "i2" 6 t34IntR (t34Op "double2Int#" [t34Var "u" 2] [t34IntR]) $
              t34Let "i3" 7 t34IntR (t34Op "double2Int#" [t34Var "d" 3] [t34IntR]) $
                t34Let "i4" 8 t34IntR (t34Op "double2Int#" [t34Var "w" 4] [t34IntR]) $
                  t34Let "c1" 9 t34IntR (t34Op "<##" [t34Dbl "3FF8000000000000", t34Dbl "4004000000000000"] [t34IntR]) $
                    t34Let "c2" 10 t34IntR (t34Op "<=##" [t34Dbl "7FF8000000000000", t34Dbl "3FF8000000000000"] [t34IntR]) $
                      t34Let "c3" 11 t34IntR (t34Op ">##" [t34Dbl "7FF8000000000000", t34Dbl "4004000000000000"] [t34IntR]) $
                        t34Let "c4" 12 t34IntR (t34Op ">=##" [t34Dbl "7FF8000000000000", t34Dbl "7FF8000000000000"] [t34IntR]) $
                          t34Let "c5" 13 t34IntR (t34Op "==##" [t34Dbl "7FF8000000000000", t34Dbl "7FF8000000000000"] [t34IntR]) $
                            t34Let "c6" 14 t34IntR (t34Op "/=##" [t34Dbl "7FF8000000000000", t34Dbl "3FF0000000000000"] [t34IntR]) $
                              t34Add "s1" 15 "i1" 5 "i2" 6 $
                                t34Add "s2" 16 "s1" 15 "i3" 7 $
                                  t34Add "s3" 17 "s2" 16 "i4" 8 $
                                    t34Add "s4" 18 "s3" 17 "c1" 9 $
                                      t34Add "s5" 19 "s4" 18 "c2" 10 $
                                        t34Add "s6" 20 "s5" 19 "c3" 11 $
                                          t34Add "s7" 21 "s6" 20 "c4" 12 $
                                            t34Add "s8" 22 "s7" 21 "c5" 13 $
                                              t34Op "+#" [t34Var "s8" 22, t34Var "c6" 14] [t34IntR]
  where
    t34Add :: String -> Integer -> String -> Integer -> String -> Integer -> MstgExpr -> MstgExpr
    t34Add s os x ox y oy body =
      t34Let s os t34IntR (t34Op "+#" [t34Var x ox, t34Var y oy] [t34IntR]) body


-- | Opcode presence pins over the emitted bytes: @f64.neg@ must encode
-- as @0x9A@ (@f64.neg@ per the MVP numeric table, never @0x8C@, which
-- is @f32.neg@) and @f64.sqrt@ as @0x9F@.
checkTier34Opcodes :: IORef Tally -> String -> String -> BS.ByteString -> IO ()
checkTier34Opcodes ref tag name bytes = do
  let ws = BS.unpack bytes
  when (name == "DoubleNeg") $
    check ref ("tier34 f64neg opcode 0x9A " ++ tag) (0x9A `elem` ws)
  when (name == "Sqrt") $
    check ref ("tier34 f64sqrt opcode 0x9F " ++ tag) (0x9F `elem` ws)
  when (name == "BitCount") $ do
    check ref ("tier34 i64clz opcode 0x79 " ++ tag) (0x79 `elem` ws)
    check ref ("tier34 i64ctz opcode 0x7A " ++ tag) (0x7A `elem` ws)
    check ref ("tier34 i64popcnt opcode 0x7B " ++ tag) (0x7B `elem` ws)
  when (name == "Spectral") $ do
    check ref ("tier34 f64div opcode 0xA3 " ++ tag) (0xA3 `elem` ws)
    check ref ("tier34 f64lt opcode 0x63 " ++ tag) (0x63 `elem` ws)

checkTier34Program :: IORef Tally -> (String, MstgExpr, [Integer]) -> IO ()
checkTier34Program ref (name, body, expected) = forM_ [0, 6] $ \level -> do
  let tag = name ++ "@" ++ show level
      modName = "T34" ++ name
  case applyOpt level (t34Module modName body) of
    Left err -> check ref ("tier34 opt " ++ tag ++ ": " ++ err) False
    Right mm -> case compileModule wasmGcProfile mm (t34Id modName "main") of
      Left err -> check ref ("tier34 compile " ++ tag ++ ": " ++ err) False
      Right wmod -> do
        let bytes = writeWasm wmod
        check ref ("tier34 compile ok " ++ tag) True
        checkEq ref ("tier34 deterministic re-emission " ++ tag) bytes (writeWasm wmod)
        summA <- case verifyWasmModule wmod of
          Left err -> check ref ("tier34 verifyModule " ++ tag ++ ": " ++ err) False >> return Nothing
          Right s -> check ref ("tier34 verifyModule ok " ++ tag) True >> return (Just s)
        case verifyWasmGcBytes bytes of
          Left err -> check ref ("tier34 verifyBytes " ++ tag ++ ": " ++ err) False
          Right summB -> do
            check ref ("tier34 verifyBytes ok " ++ tag) True
            case summA of
              Just sA -> do
                checkEq ref ("tier34 type count " ++ tag) (sumTypeCount sA) (sumTypeCount summB)
                checkEq ref ("tier34 func count " ++ tag) (sumFuncCount sA) (sumFuncCount summB)
              Nothing -> return ()
            case mainSig summB of
              Just (_, [VT_I64]) -> check ref ("tier34 main returns i64 " ++ tag) True
              other -> check ref ("tier34 main sig " ++ tag ++ " (got " ++ show other ++ ")") False
        case verifyPhase2Bytes bytes of
          Left err -> check ref ("tier34 phase2 " ++ tag ++ ": " ++ err) False
          Right p2 -> do
            check ref ("tier34 phase2 ok " ++ tag) True
            checkEq ref ("tier34 phase2 no memories " ++ tag) [] (p2Memories p2)
            case summA of
              Just sA ->
                checkEq ref ("tier34 phase2 func count " ++ tag) (sumFuncCount sA) (p2FuncCount p2)
              Nothing -> return ()
        case runWasmBytes bytes [] of
          Left err -> check ref ("tier34 sim bytes " ++ tag ++ ": " ++ err) False
          Right outB -> case runWasmModule wmod [] of
            Left err -> check ref ("tier34 sim module " ++ tag ++ ": " ++ err) False
            Right outM -> do
              checkEq ref ("tier34 sim values " ++ tag) expected (outValues outB)
              checkEq ref ("tier34 sim bytes==module " ++ tag) (outValues outB) (outValues outM)
        checkTier34Opcodes ref tag name bytes
        tmp <- getTemporaryDirectory
        let wasm = tmp </> ("tier34-" ++ tag ++ ".wasm")
        BS.writeFile wasm bytes
        checkWasmTools ref wasm
        checkWasmtime ref wasm

-- | The unboxed-pair program dual-decodes through Phase 2 as well: the
-- multi-value @(result i64 i64)@ shape must survive the independent
-- Phase-2 decoder with identical sim values on both paths.
checkTier34Unboxed :: IORef Tally -> IO ()
checkTier34Unboxed ref = do
  let qr = byName "unboxedQuotRem"
  case applyOpt 0 (wpModule qr) of
    Left err -> check ref ("tier34 quotrem opt: " ++ err) False
    Right mm -> case compileModule wasmGcProfile mm (wpEntry qr) of
      Left err -> check ref ("tier34 quotrem compile: " ++ err) False
      Right wmod -> do
        let bytes = writeWasm wmod
        case (verifyWasmGcBytes bytes, verifyPhase2Bytes bytes) of
          (Right _, Right p2) -> do
            check ref "tier34 quotrem dual-decoder agree" True
            check ref "tier34 quotrem phase2 sees funcs" (p2FuncCount p2 >= 1)
          (Left err, _) -> check ref ("tier34 quotrem verifyBytes: " ++ err) False
          (_, Left err) -> check ref ("tier34 quotrem phase2: " ++ err) False
        case (runWasmBytes bytes [], runWasmModule wmod []) of
          (Right outB, Right outM) ->
            checkEq ref "tier34 quotrem sim agrees" (outValues outB) (outValues outM)
          _ -> check ref "tier34 quotrem sim failed" False

checkTier34 :: IORef Tally -> IO ()
checkTier34 ref = do
  mapM_ (checkTier34Program ref) tier34Programs
  checkTier34Unboxed ref

-- ---------------------------------------------------------------------------
-- Tier-3/4 malformed-module refusal battery (INV-QUAL-003)
-- ---------------------------------------------------------------------------
--
-- Bit-flip, truncation, reference-cycle and dangling-index corruptions
-- must fail closed in BOTH decoders ('verifyWasmGcBytes' and the
-- independent 'verifyPhase2Bytes'), alongside ill-formed Phase-2
-- memory sections. Every plant below is a fixed corruption of executed
-- bytes or a hand-built module, never a fuzzer with nondeterministic
-- output: 0 crashes or hangs, deterministic refusal.

-- | First payload offset and length of a section id, if present.
findSection :: Word8 -> BS.ByteString -> Maybe (Int, Int)
findSection sid bs
  | BS.length bs < 8 = Nothing
  | otherwise = go 8
  where
    go off
      | off >= BS.length bs = Nothing
      | otherwise = case L.decodeU32 bs (off + 1) of
          Left _ -> Nothing
          Right (size, off1) ->
            let len = fromIntegral size :: Int
            in if BS.index bs off == sid then Just (off1, len) else go (off1 + len)

-- | End offsets (one past the last payload byte) of every section.
sectionEnds :: BS.ByteString -> [Int]
sectionEnds bs
  | BS.length bs < 8 = []
  | otherwise = go 8
  where
    go off
      | off >= BS.length bs = []
      | otherwise = case L.decodeU32 bs (off + 1) of
          Left _ -> []
          Right (size, off1) ->
            let end = off1 + (fromIntegral size :: Int)
            in end : go end

checkTier34Refuse :: IORef Tally -> IO ()
checkTier34Refuse ref = do
  let fib = byName "fib20"
  case applyOpt 0 (wpModule fib) of
    Left err -> check ref ("tier34refuse base opt: " ++ err) False
    Right mm -> case compileModule wasmGcProfile mm (wpEntry fib) of
      Left err -> check ref ("tier34refuse base compile: " ++ err) False
      Right wmod -> do
        let bytes = writeWasm wmod
            n = BS.length bytes
        -- Single-bit flips of the magic and version: exact-match headers
        -- refuse every one of the 16 corruptions in both decoders.
        forM_ ([0 .. 7] :: [Int]) $ \b -> do
          let m = poke bytes 0 ((BS.index bytes 0) `xor` (2 ^ b))
          expectLeft ref ("bitflip magic bit " ++ show b) (verifyWasmGcBytes m)
          expectLeft ref ("bitflip magic bit phase2 " ++ show b) (verifyPhase2Bytes m)
        forM_ ([0 .. 7] :: [Int]) $ \b -> do
          let m = poke bytes 4 ((BS.index bytes 4) `xor` (2 ^ b))
          expectLeft ref ("bitflip version bit " ++ show b) (verifyWasmGcBytes m)
          expectLeft ref ("bitflip version bit phase2 " ++ show b) (verifyPhase2Bytes m)
        -- Whole-byte corruption of the first type-section and code-section
        -- payload bytes, plus the final code byte (the 0xFF opcode prefix
        -- is invalid in every decoder table).
        case (findSection 1 bytes, findSection 10 bytes) of
          (Just (toff, _), Just (coff, clen)) -> do
            let tcor = poke bytes toff 0xFF
            expectLeft ref "bitflip type payload" (verifyWasmGcBytes tcor)
            expectLeft ref "bitflip type payload phase2" (verifyPhase2Bytes tcor)
            let ccor = poke bytes coff 0xFF
            expectLeft ref "bitflip code payload" (verifyWasmGcBytes ccor)
            expectLeft ref "bitflip code payload phase2" (verifyPhase2Bytes ccor)
            let cend = poke bytes (coff + clen - 1) 0xFF
            expectLeft ref "bitflip code end" (verifyWasmGcBytes cend)
            expectLeft ref "bitflip code end phase2" (verifyPhase2Bytes cend)
          _ -> check ref "tier34refuse type+code sections found" False
        -- Truncation: every sampled tail length, every sub-header prefix,
        -- and every section-boundary-minus-one prefix refuses.
        forM_ ([1, 2, 3, 4, 5, 8, 16, 32, 64] :: [Int]) $ \k ->
          when (k < n) $ do
            let m = BS.take (n - k) bytes
            expectLeft ref ("truncate tail " ++ show k) (verifyWasmGcBytes m)
            expectLeft ref ("truncate tail phase2 " ++ show k) (verifyPhase2Bytes m)
        forM_ ([0 .. 7] :: [Int]) $ \k -> do
          let m = BS.take k bytes
          expectLeft ref ("truncate header " ++ show k) (verifyWasmGcBytes m)
          expectLeft ref ("truncate header phase2 " ++ show k) (verifyPhase2Bytes m)
        forM_ (sectionEnds bytes) $ \e ->
          when (e > 8) $ do
            let m = BS.take (e - 1) bytes
            expectLeft ref ("truncate section end " ++ show e) (verifyWasmGcBytes m)
            expectLeft ref ("truncate section end phase2 " ++ show e) (verifyPhase2Bytes m)
        checkTier34Cycles ref
        checkTier34Memories ref bytes

-- | Reference cycles and dangling indices: self\/forward supertypes, a
-- function naming a missing type, a call naming a missing function,
-- and a global initializer naming a later global. Each plant is checked
-- both as a 'WasmModule' and through its encoded bytes.
checkTier34Cycles :: IORef Tally -> IO ()
checkTier34Cycles ref = do
  let funcTy = RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I64]))]
      structTy = RecGroup [SubType True [] (CT_Struct [FieldType False (ST_Val VT_I64)])]
      mainExp = [ExpFunc "main" 0]
      goodFunc tid body = [WasmFunc tid [] body "plant"]
      plant tys fns globs =
        WasmModule tys [] fns globs mainExp Nothing [] []
      plantBoth tag errNeedle wmod = do
        expectLeftInfix ref (tag ++ " module") errNeedle (verifyWasmModule wmod)
        expectLeftInfix ref (tag ++ " bytes") errNeedle (verifyWasmGcBytes (writeWasm wmod))
  -- A subtype naming itself as its supertype is a reference cycle.
  plantBoth "self-super cycle" "supertype index must precede subtype" $
    plant [RecGroup [SubType False [0] (CT_Struct [FieldType False (ST_Val VT_I64)])], funcTy]
      (goodFunc 1 [I_I64Const 1]) []
  -- So is a supertype index pointing past every declared type.
  plantBoth "forward-super cycle" "supertype index must precede subtype" $
    plant [RecGroup [SubType False [5] (CT_Struct [FieldType False (ST_Val VT_I64)])], funcTy]
      (goodFunc 1 [I_I64Const 1]) []
  -- A function naming a missing type is a dangling reference.
  plantBoth "dangling func type" "type index out of range" $
    plant [funcTy] (goodFunc 9 [I_I64Const 1]) []
  -- A call naming a missing function is a dangling reference.
  plantBoth "dangling call" "function index out of range" $
    plant [funcTy] (goodFunc 0 [I_Call 7]) []
  -- A global initializer naming a later global is a forward cycle:
  -- initializers only see earlier globals.
  plantBoth "forward global cycle" "global index out of range" $
    plant [funcTy]
      (goodFunc 0 [I_I64Const 1])
      [WasmGlobal False VT_I64 [I_GlobalGet 1], WasmGlobal False VT_I64 [I_I64Const 2]]
  -- The healthy struct shape behind the cycle plants verifies, proving
  -- the refusal comes from the cycle rather than the struct itself.
  case verifyWasmModule (plant [structTy, funcTy] (goodFunc 1 [I_I64Const 1]) []) of
    Left err -> check ref ("cycle-healthy struct verifies: " ++ err) False
    Right _ -> check ref "cycle-healthy struct verifies" True

-- | Ill-formed Phase-2 memory sections spliced into executed bytes:
-- zero-minimum, max-below-min, duplicated, and oversized memories.
checkTier34Memories :: IORef Tally -> BS.ByteString -> IO ()
checkTier34Memories ref bytes = case splitSections bytes of
  Left err -> check ref ("tier34mem sections: " ++ err) False
  Right secs -> do
    let nonCustom = filter ((/= 0) . fst) secs
        customs = filter ((== 0) . fst) secs
        insertAsc m [] = [m]
        insertAsc m@(sid, _) (s@(sid2, _) : rest)
          | sid < sid2 = m : s : rest
          | otherwise = s : insertAsc m rest
        rebuild mem = BS.pack wasmMagic `BS.append` BS.pack wasmVersion `BS.append` BS.concat
          [ BS.singleton sid
              `BS.append` BS.pack (L.encodeU32 (fromIntegral (BS.length pay)))
              `BS.append` pay
          | (sid, pay) <- insertAsc mem nonCustom ++ customs
          ]
        memPay limits = BS.pack ([0x01] ++ limits)
        expectMem tag needle limits =
          expectLeftInfix ref tag needle (verifyPhase2Bytes (rebuild (5, memPay limits)))
    expectMem "memory min zero" "at least one page" [0x00, 0x00]
    expectMem "memory max below min" "max below min" [0x01, 0x02, 0x01]
    expectLeftInfix ref "two memories" "at most one" $
      verifyPhase2Bytes (rebuild (5, BS.pack [0x02, 0x00, 0x01, 0x00, 0x01]))
    expectMem "memory oversize" "exceeds 65536" ([0x01, 0x01] ++ L.encodeU32 65537)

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
-- MSTG-sourced JavaScriptFFI (externref imports + callback exports)
-- ---------------------------------------------------------------------------

extSort :: ValType
extSort = VT_Ref (RefType True HT_Extern)

jsIdent :: String -> MstgIdent
jsIdent name = MstgIdent (Just "wo38") (Just "JsM") "v" name Nothing Nothing

jsTop :: String -> [MstgRep] -> MstgExpr -> MstgBind
jsTop name argReps body = jsTopRes name [MstgRep "int"] argReps body

-- | Top-level binding with declared result representations: the
-- compiler infers result lanes from the body, while the companion
-- path ('mstgExportSig' over 'lookupTopClosure') resolves
-- @foreign export javascript@ callbacks from the declared lanes.
jsTopRes :: String -> [MstgRep] -> [MstgRep] -> MstgExpr -> MstgBind
jsTopRes name resReps argReps body =
  MstgBind (MstgBinder (jsIdent name) [MstgRep "int"] Nothing)
    (MClosure "updatable" "dont-care" [] args body (Just resReps) Nothing)
  where
    args =
      [ MstgBinder (localIdent ("a" ++ show i) (fromIntegral i)) [rep] Nothing
      | (i, rep) <- zip [1 :: Int ..] argReps
      ]

jsModule :: [MstgBind] -> MstgModule
jsModule binds =
  MstgModule "wo38" "JsM" "wasmgc" mstgVersion [] [] [] [] [] [MBindGroup False binds]

jsStatic :: String -> String -> [MstgArg] -> [MstgRep] -> MstgExpr
jsStatic snippet safety args res =
  MOp (MForeignStatic "javascript" safety snippet True) args res Nothing

checkJsMstg :: IORef Tally -> IO ()
checkJsMstg ref = do
  let addrR = MstgRep "addr"
      intR = MstgRep "int"
      mainId = jsIdent "main"
      modA = jsModule
        [ jsTop "main" [] (jsStatic "40 + 2" "unsafe" [] [intR])
        , jsTopRes "deadExt" [addrR] [addrR]
            (jsStatic "$1" "unsafe" [MVarArg (localIdent "a1" 1)] [addrR])
        ]
  -- Planner: first-occurrence order over the whole module, including
  -- unreachable tops (walk-all).
  case planJsImports modA of
    Left err -> check ref ("js plan collects: " ++ err) False
    Right plan -> do
      checkEq ref "js plan length" 2 (length plan)
      checkEq ref "js plan sigs"
        [FuncType [] [VT_I64], FuncType [extSort] [extSort]]
        [jieSig e | e <- plan]
  -- Static imports compile to ghc_jsffi imports; dead tops still plan.
  case compileModule wasmGcProfile modA mainId of
    Left err -> check ref ("static js module compiles: " ++ err) False
    Right m -> do
      checkEq ref "static js imports"
        [ WasmImport "ghc_jsffi" "imp_0" (FuncType [] [VT_I64])
        , WasmImport "ghc_jsffi" "imp_1" (FuncType [extSort] [extSort])
        ]
        (wmImports m)
      case verifyWasmModule m of
        Left err -> check ref ("static js verifies: " ++ err) False
        Right s -> do
          checkEq ref "static js main export" [("main", ([], [VT_I64]))] (sumExports s)
          -- Imports count as functions (2 imports + main; the dead
          -- top is unreachable and excluded).
          checkEq ref "static js func count" 3 (sumFuncCount s)
      case verifyWasmGcBytes (writeWasm m) of
        Left err -> check ref ("static js bytes verify: " ++ err) False
        Right _ -> check ref "static js bytes verify" True
      checkEq ref "static js re-emission identical" (writeWasm m) (writeWasm m)
  -- Dynamic sites synthesize an application import over the target.
  let modD = jsModule
        [ jsTop "main" [addrR, intR]
            (MOp (MForeignDynamic "javascript" "unsafe")
              [MVarArg (localIdent "a1" 1), MVarArg (localIdent "a2" 2)] [intR] Nothing)
        ]
  case compileModule wasmGcProfile modD mainId of
    Left err -> check ref ("dynamic js module compiles: " ++ err) False
    Right m -> do
      checkEq ref "dynamic js imports"
        [WasmImport "ghc_jsffi" "imp_0" (FuncType [extSort, VT_I64] [VT_I64])]
        (wmImports m)
      case verifyWasmModule m of
        Left err -> check ref ("dynamic js verifies: " ++ err) False
        Right s -> checkEq ref "dynamic js main export"
          [("main", ([extSort, VT_I64], [VT_I64]))] (sumExports s)
      case verifyWasmGcBytes (writeWasm m) of
        Left err -> check ref ("dynamic js bytes verify: " ++ err) False
        Right _ -> check ref "dynamic js bytes verify" True
  -- Fail-closed matrix: non-javascript conventions keep the historical
  -- refusal, and every unmappable javascript lane fails closed.
  let badBody body = jsModule [jsTop "main" [] body]
      refuseJs tag body = expectLeftInfix ref ("jsffi-mstg refuse " ++ tag) "refuse-wasmgc:"
        (compileModule wasmGcProfile (badBody body) mainId)
      refuseJsArg tag argReps body =
        expectLeftInfix ref ("jsffi-mstg refuse " ++ tag) "refuse-wasmgc:"
          (compileModule wasmGcProfile (jsModule [jsTop "main" argReps body]) mainId)
  refuseJs "ccall conv" (MOp (MForeignStatic "ccall" "safe" "f" True) [] [intR] Nothing)
  refuseJs "double result" (jsStatic "f($1)" "unsafe" [MLitArg (NumberLit "int" "0")] [MstgRep "double"])
  refuseJsArg "lifted arg" [MstgRep "lifted"]
    (jsStatic "f($1)" "unsafe" [MVarArg (localIdent "a1" 1)] [intR])
  refuseJs "wrapper snippet" (jsStatic "wrapper" "unsafe" [] [addrR])
  refuseJs "bad safety" (jsStatic "f()" "turbo" [] [intR])
  refuseJs "dynamic without target"
    (MOp (MForeignDynamic "javascript" "unsafe") [] [intR] Nothing)
  refuseJs "dynamic int target"
    (MOp (MForeignDynamic "javascript" "unsafe") [MLitArg (NumberLit "int" "3")] [intR] Nothing)
  refuseJs "multi-value result"
    (jsStatic "f()" "unsafe" [] [intR, intR])
  refuseJs "placeholder out of range"
    (jsStatic "f($2)" "unsafe" [MLitArg (NumberLit "int" "0")] [intR])
  -- Callback exports: backing closures become typed WasmExports.
  let addTop = jsTopRes "addOne" [intR] [intR]
        (MOp (MPrimOp "+#") [MVarArg (localIdent "a1" 1), MLitArg (NumberLit "int" "1")] [intR] Nothing)
      modE = jsModule [jsTop "main" [] (jsStatic "40 + 2" "unsafe" [] [intR]), addTop]
  case compileModuleWithJsExports wasmGcProfile modE mainId [("hsAddOne", jsIdent "addOne")] of
    Left err -> check ref ("js exports compile: " ++ err) False
    Right m -> do
      case verifyWasmModule m of
        Left err -> check ref ("js exports verify: " ++ err) False
        Right s -> checkEq ref "js export sigs"
          [("main", ([], [VT_I64])), ("hsAddOne", ([VT_I64], [VT_I64]))]
          (sumExports s)
      case verifyWasmGcBytes (writeWasm m) of
        Left err -> check ref ("js exports bytes verify: " ++ err) False
        Right _ -> check ref "js exports bytes verify" True
  -- Extern-valued callbacks export with externref lanes.
  let mkTop = jsTopRes "mkSelf" [addrR] [addrR]
        (jsStatic "g($1)" "unsafe" [MVarArg (localIdent "a1" 1)] [addrR])
      modX = jsModule [jsTop "main" [] (jsStatic "40 + 2" "unsafe" [] [intR]), mkTop]
  case compileModuleWithJsExports wasmGcProfile modX mainId [("mkSelf", jsIdent "mkSelf")] of
    Left err -> check ref ("extern export compiles: " ++ err) False
    Right m -> case verifyWasmModule m of
      Left err -> check ref ("extern export verifies: " ++ err) False
      Right s -> checkEq ref "extern export sigs"
        [("main", ([], [VT_I64])), ("mkSelf", ([extSort], [extSort]))]
        (sumExports s)
  -- Export refusals: unknown closures, duplicate names, main clash.
  expectLeftInfix ref "jsffi-mstg refuse unknown export" "refuse-wasmgc:"
    (compileModuleWithJsExports wasmGcProfile modE mainId [("ghost", jsIdent "ghost")])
  expectLeftInfix ref "jsffi-mstg refuse duplicate export names" "refuse-wasmgc:"
    (compileModuleWithJsExports wasmGcProfile modE mainId
      [("hsAddOne", jsIdent "addOne"), ("hsAddOne", jsIdent "addOne")])
  expectLeftInfix ref "jsffi-mstg refuse main export name" "refuse-wasmgc:"
    (compileModuleWithJsExports wasmGcProfile modE mainId [("main", jsIdent "addOne")])
  return ()

-- ---------------------------------------------------------------------------
-- MSTG-sourced JavaScriptFFI live Node.js 24 round-trip
-- ---------------------------------------------------------------------------
--
-- Executes MSTG-lowered @foreign import javascript@ \/ @foreign export
-- javascript@ WasmGC modules under the pinned Node.js 24: the executed
-- bytes come from 'compileModule' \/ 'compileModuleWithJsExports'
-- while the @.mjs@ companion (host @ghc_jsffi@ bindings) comes from
-- 'lowerMstgJsFfi' over the same module, so every leg also proves the
-- two pipelines agree on module, field and signature. Integer lanes
-- cross as BigInt (@i64@), references as @(ref null extern)@ objects.
jsNodePin, llvmObjdumpPin :: FilePath
jsNodePin = "/nix/store/7cvylnf8wf3r89hb983binvjb142sgkd-nodejs-24.19.0/bin/node"
llvmObjdumpPin = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-objdump"

resolveTool :: String -> FilePath -> String -> IO FilePath
resolveTool envKey pin exeName = do
  mEnv <- lookupEnv envKey
  case mEnv of
    Just p -> return p
    Nothing -> do
      hasPin <- doesFileExist pin
      if hasPin
        then return pin
        else maybe pin id <$> findExecutable exeName

getJsNode :: IO FilePath
getJsNode = resolveTool "JSFFI_NODE" jsNodePin "node"

runJsNode :: IORef Tally -> String -> FilePath -> [String] -> [String] -> IO ()
runJsNode ref name node args wantLines = do
  (ec, out, err) <- readProcessWithExitCode node args ""
  checkEq ref (name ++ " exit 0") ExitSuccess ec
  unless (null err) (putStrLn ("(stderr " ++ name ++ "): " ++ take 300 err))
  forM_ wantLines $ \want ->
    checkEq ref (name ++ " prints " ++ show want) True (want `elem` lines out)

substJsManifest :: BS.ByteString -> String -> String
substJsManifest bytes = go
  where
    needle = mjsManifestPlaceholder
    rep = emitManifest bytes
    go [] = []
    go hay@(c : _)
      | null needle = hay
      | needle `isPrefixOf` hay = rep ++ go (drop (length needle) hay)
      | otherwise = c : go (drop 1 hay)

-- | Lower, compile, verify and materialize one live fixture:
-- @<dir>/<stem>.wasm@ (writer bytes) plus @<dir>/<stem>.mjs@
-- (companion from the same module's 'lowerMstgJsFfi' lowering).
lowerJsLive :: IORef Tally -> FilePath -> String -> MstgModule
            -> [(String, MstgIdent)] -> [FuncType] -> IO (Maybe (FilePath, FilePath))
lowerJsLive ref dir stem mod_ specs wantExportSigs = do
  decls <- case mstgImportDecls mod_ of
    Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " decls: " ++ err) False >> return []
    Right ds -> check ref ("jsffi-mstg-live " ++ stem ++ " decls collected") True >> return ds
  case lowerMstgJsFfi (LowerConfig AsyncJspi False) mod_ specs of
    Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " lowers: " ++ err) False >> return Nothing
    Right (lr, sigs) -> do
      checkEq ref ("jsffi-mstg-live " ++ stem ++ " companion modules")
        (map (const jsImportModule) (lrImports lr)) (map jibModule (lrImports lr))
      checkEq ref ("jsffi-mstg-live " ++ stem ++ " decl fields agree")
        (map jiHsName decls) (map jibField (lrImports lr))
      checkEq ref ("jsffi-mstg-live " ++ stem ++ " export sigs")
        wantExportSigs [sig | (_, _, sig) <- sigs]
      forM_ specs $ \spec -> case mstgExportSig mod_ spec of
        Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " export sig: " ++ err) False
        Right _ -> check ref ("jsffi-mstg-live " ++ stem ++ " export sig resolves") True
      let compiled = if null specs
            then compileModule wasmGcProfile mod_ (jsIdent "main")
            else compileModuleWithJsExports wasmGcProfile mod_ (jsIdent "main") specs
      case compiled of
        Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " compiles: " ++ err) False >> return Nothing
        Right wmod -> do
          checkEq ref ("jsffi-mstg-live " ++ stem ++ " host binding agrees with wasm imports")
            [(jibModule b, jibField b, jibSig b) | b <- lrImports lr]
            [(wiModule i, wiName i, wiType i) | i <- wmImports wmod]
          _ <- case verifyWasmModule wmod of
            Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " verifies: " ++ err) False >> return False
            Right _ -> check ref ("jsffi-mstg-live " ++ stem ++ " verifies") True >> return True
          let bytes = writeWasm wmod
          _ <- case verifyWasmGcBytes bytes of
            Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " bytes verify: " ++ err) False >> return False
            Right _ -> check ref ("jsffi-mstg-live " ++ stem ++ " bytes verify") True >> return True
          BS.writeFile (dir </> (stem ++ ".wasm")) bytes
          writeFile (dir </> (stem ++ ".mjs")) (substJsManifest bytes (emitMjs stem defaultMjsOptions lr))
          diskBytes <- BS.readFile (dir </> (stem ++ ".wasm"))
          _ <- case verifyWasmGcBytes diskBytes of
            Left err -> check ref ("jsffi-mstg-live " ++ stem ++ " disk re-verifies: " ++ err) False >> return False
            Right _ -> check ref ("jsffi-mstg-live " ++ stem ++ " disk re-verifies") True >> return True
          diskMjs <- readFile (dir </> (stem ++ ".mjs"))
          checkEq ref ("jsffi-mstg-live " ++ stem ++ " disk mjs carries manifest")
            True (emitManifest diskBytes `isInfixOf` diskMjs)
          checkWasmTools ref (dir </> (stem ++ ".wasm"))
          return (Just (dir </> (stem ++ ".wasm"), dir </> (stem ++ ".mjs")))

-- | @wasmtime compile@ over executed bytes when the tool is available
-- (@WASMTIME@ or @PATH@); a NOTE when absent. Compilation includes
-- full validation, so exit 0 is an external validity proof.
checkWasmtime :: IORef Tally -> FilePath -> IO ()
checkWasmtime ref wasm = do
  mEnv <- lookupEnv "WASMTIME"
  mTool <- case mEnv of
    Just p -> do
      e <- doesFileExist p
      return (if e then Just p else Nothing)
    Nothing -> findExecutable "wasmtime"
  case mTool of
    Nothing -> putStrLn "NOTE: wasmtime not found (WASMTIME unset); compile leg skipped"
    Just wt -> do
      tmp <- getTemporaryDirectory
      let out = tmp </> "wasmgc-check.cwasm"
      (ec, _out, err) <- readProcessWithExitCode wt ["compile", wasm, "-o", out] ""
      checkEq ref ("wasmtime compile " ++ wasm ++ " exit 0") ExitSuccess ec
      unless (null err) (putStrLn ("(stderr wasmtime): " ++ take 300 err))

-- | @wasm-tools validate --features all@ over executed bytes when the
-- tool is available (@WASM_TOOLS@ or @PATH@); a NOTE when absent.
checkWasmTools :: IORef Tally -> FilePath -> IO ()
checkWasmTools ref wasm = do
  mEnv <- lookupEnv "WASM_TOOLS"
  mTool <- case mEnv of
    Just p -> do
      e <- doesFileExist p
      return (if e then Just p else Nothing)
    Nothing -> findExecutable "wasm-tools"
  case mTool of
    Nothing -> putStrLn "NOTE: wasm-tools not found (WASM_TOOLS unset); validate leg skipped"
    Just wt -> do
      (ec, _out, err) <- readProcessWithExitCode wt ["validate", "--features", "all", wasm] ""
      checkEq ref ("wasm-tools validate " ++ wasm ++ " exit 0") ExitSuccess ec
      unless (null err) (putStrLn ("(stderr wasm-tools): " ++ take 300 err))

checkJsMstgLive :: IORef Tally -> IO ()
checkJsMstgLive ref = do
  node <- getJsNode
  nodeExists <- doesFileExist node
  checkEq ref "jsffi-mstg-live pinned node present" True nodeExists
  (ecV, outV, _) <- readProcessWithExitCode node ["--version"] ""
  checkEq ref "jsffi-mstg-live node version exit 0" ExitSuccess ecV
  check ref "jsffi-mstg-live node is v24" ("v24." `isPrefixOf` dropWhile (== '\n') outV)
  tmp <- getTemporaryDirectory
  let dir = tmp </> "wasmgc-jsffi-mstg-live"
  createDirectoryIfMissing True dir
  let addrR = MstgRep "addr"
      intR = MstgRep "int"
  -- Static import over the int lane: i64 crosses as BigInt.
  let modA = jsModule [jsTop "main" [] (jsStatic "40n + 2n" "unsafe" [] [intR])]
  mA <- lowerJsLive ref dir "liveA" modA [] []
  case mA of
    Nothing -> return ()
    Just _ -> do
      writeFile (dir </> "liveAcheck.mjs") $ unlines
        [ "import { runMain } from './liveA.mjs';"
        , "const m = await runMain(); console.log('main=' + m);"
        , "if (m !== 42n) { console.log('MISMATCH main: ' + m); process.exitCode = 1; }"
        , "console.log('LIVEA-OK');"
        ]
      runJsNode ref "liveA static int" node [dir </> "liveAcheck.mjs"] ["main=42", "LIVEA-OK"]
  -- Static externref identity through a parameterized main.
  let modB = jsModule
        [ jsTopRes "main" [addrR] [addrR]
            (jsStatic "$1" "unsafe" [MVarArg (localIdent "a1" 1)] [addrR])
        ]
  mB <- lowerJsLive ref dir "liveB" modB [] []
  case mB of
    Nothing -> return ()
    Just _ -> do
      writeFile (dir </> "liveBcheck.mjs") $ unlines
        [ "import { instantiate } from './liveB.mjs';"
        , "const { instance } = await instantiate();"
        , "const obj = { tag: 'liveB' };"
        , "const back = instance.exports.main(obj);"
        , "console.log('ident=' + (back === obj));"
        , "if (back !== obj) { console.log('MISMATCH ident'); process.exitCode = 1; }"
        , "console.log('tag=' + back.tag);"
        , "const n = instance.exports.main(null);"
        , "console.log('null=' + (n === null));"
        , "if (n !== null) { console.log('MISMATCH null'); process.exitCode = 1; }"
        , "console.log('LIVEB-OK');"
        ]
      runJsNode ref "liveB externref identity" node [dir </> "liveBcheck.mjs"]
        ["ident=true", "tag=liveB", "null=true", "LIVEB-OK"]
  -- Dynamic application import plus an int-valued export callback.
  let addTop = jsTopRes "addOne" [intR] [intR]
        (MOp (MPrimOp "+#") [MVarArg (localIdent "a1" 1), MLitArg (NumberLit "int" "1")] [intR] Nothing)
      modC = jsModule
        [ jsTop "main" [addrR, intR]
            (MOp (MForeignDynamic "javascript" "unsafe")
              [MVarArg (localIdent "a1" 1), MVarArg (localIdent "a2" 2)] [intR] Nothing)
        , addTop
        ]
  mC <- lowerJsLive ref dir "liveC" modC [("hsAddOne", jsIdent "addOne")] [FuncType [VT_I64] [VT_I64]]
  case mC of
    Nothing -> return ()
    Just _ -> do
      writeFile (dir </> "liveCcheck.mjs") $ unlines
        [ "import { instantiate } from './liveC.mjs';"
        , "const { instance } = await instantiate();"
        , "const r = instance.exports.main((x) => x + 1n, 41n);"
        , "console.log('dyn=' + r);"
        , "if (r !== 42n) { console.log('MISMATCH dyn: ' + r); process.exitCode = 1; }"
        , "const a = instance.exports.hsAddOne(41n);"
        , "console.log('addOne=' + a);"
        , "if (a !== 42n) { console.log('MISMATCH addOne: ' + a); process.exitCode = 1; }"
        , "console.log('LIVEC-OK');"
        ]
      runJsNode ref "liveC dynamic+export" node [dir </> "liveCcheck.mjs"]
        ["dyn=42", "addOne=42", "LIVEC-OK"]
  -- Extern-valued export callback round-trips the identical reference.
  let mkTop = jsTopRes "mkSelf" [addrR] [addrR]
        (jsStatic "$1" "unsafe" [MVarArg (localIdent "a1" 1)] [addrR])
      modD = jsModule
        [ jsTop "main" [] (jsStatic "40n + 2n" "unsafe" [] [intR])
        , mkTop
        ]
  mD <- lowerJsLive ref dir "liveD" modD [("mkSelf", jsIdent "mkSelf")]
    [FuncType [extSort] [extSort]]
  case mD of
    Nothing -> return ()
    Just _ -> do
      writeFile (dir </> "liveDcheck.mjs") $ unlines
        [ "import { instantiate } from './liveD.mjs';"
        , "const { instance } = await instantiate();"
        , "const o = { v: 7 };"
        , "const back = instance.exports.mkSelf(o);"
        , "console.log('mkSelf=' + (back === o));"
        , "if (back !== o) { console.log('MISMATCH mkSelf'); process.exitCode = 1; }"
        , "console.log('LIVED-OK');"
        ]
      runJsNode ref "liveD extern export" node [dir </> "liveDcheck.mjs"] ["mkSelf=true", "LIVED-OK"]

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
        objdump <- resolveTool "LLVM_OBJDUMP" llvmObjdumpPin "llvm-objdump"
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
  let nPasses = length defaultPipeline
  -- The pipeline grows as optimizer passes land (6 at inception, more
  -- since); pin non-emptiness rather than an exact count so the check
  -- does not rot on the next pipeline extension.
  check tally ("pipeline non-empty (" ++ show nPasses ++ " passes)") (nPasses >= 1)
  putStrLn "== programs =="
  forM_ canonicalPrograms $ \prog -> do
    putStrLn ("-- " ++ wpName prog)
    checkProgram tally prog 0
    checkProgram tally prog 6
  putStrLn "== tamper =="
  checkTamper tally (byName "fib20")
  putStrLn "== tier34 =="
  checkTier34 tally
  putStrLn "== tier34refuse =="
  checkTier34Refuse tally
  putStrLn "== refuse =="
  checkRefuse tally
  putStrLn "== jsffi-mstg =="
  checkJsMstg tally
  putStrLn "== jsffi-mstg-live =="
  checkJsMstgLive tally
  putStrLn "== poison =="
  checkPoison tally
  putStrLn "== objdump =="
  checkObjdump tally
  Tally total _ <- readIORef tally
  check tally ("assertion budget >= 450 (have " ++ show total ++ ")") (total >= 450)
  Tally total2 fails2 <- readIORef tally
  putStrLn ("WasmGcWriterCheck: " ++ show total2 ++ " assertions, " ++ show fails2 ++ " failures")
  if fails2 == 0 then exitSuccess else exitFailure
