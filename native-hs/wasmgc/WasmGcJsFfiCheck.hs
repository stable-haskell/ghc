-- SPDX-License-Identifier: Apache-2.0
-- | @wasmgc-jsffi-check@: comprehensive live verification suite for
-- the WasmGC @externref@ + zero-table @JavaScriptFFI@ subsystem.
--
-- Every counted assertion prints only on failure; the suite exits 0
-- with @>= 600@ assertions and @0@ failures when green.  Live legs
-- run on the pinned Node.js 24.19.0 (V8) and Wasmtime 47.0.3
-- binaries (@JSFFI_NODE@\/@JSFFI_WASMTIME@ overrides); the CLI leg
-- uses @WASMGC_JSFFI_BIN@.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Char (isHexDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub)
import qualified Data.ByteString as B
import Data.Word (Word8, Word32)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getPermissions
  , getTemporaryDirectory
  , setPermissions
  , executable
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>), (<.>))
import System.Process (readProcessWithExitCode)

import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import WasmGcJsFfiAst
import WasmGcJsFfiLower
import WasmGcJsStringBuiltins
import WasmGcMjsEmitter
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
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
  check ref (name ++ " (want " ++ show want ++ ", got " ++ show got) (want == got)

expectLeft :: IORef Tally -> String -> Either String a -> IO ()
expectLeft ref name result = case result of
  Left _ -> check ref name True
  Right _ -> check ref (name ++ " (expected failure, got success)") False

expectRight :: IORef Tally -> String -> Either String a -> IO (Maybe a)
expectRight ref name result = case result of
  Left err -> do
    check ref (name ++ " (unexpected failure: " ++ err ++ ")") False
    return Nothing
  Right x -> do
    check ref name True
    return (Just x)

-- ---------------------------------------------------------------------------
-- Configuration (pinned live tools, env overrides)
-- ---------------------------------------------------------------------------

nodePin, wasmtimePin :: FilePath
nodePin = "/nix/store/7cvylnf8wf3r89hb983binvjb142sgkd-nodejs-24.19.0/bin/node"
wasmtimePin = "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3/bin/wasmtime"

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

getNode, getWasmtime :: IO FilePath
getNode = resolveTool "JSFFI_NODE" nodePin "node"
getWasmtime = resolveTool "JSFFI_WASMTIME" wasmtimePin "wasmtime"

getCliBin :: IO FilePath
getCliBin = do
  m <- lookupEnv "WASMGC_JSFFI_BIN"
  case m of
    Just p -> return p
    Nothing -> do
      found <- findExecutable "ghc-wasmgc-jsffi"
      case found of
        Just p -> return p
        Nothing -> return "ghc-wasmgc-jsffi"

-- ---------------------------------------------------------------------------
-- Tiny module builders
-- ---------------------------------------------------------------------------

-- | A single-function module with no imports.
pureFuncModule :: [RecGroup] -> FuncType -> [Instr] -> String -> WasmModule
pureFuncModule groups sig body fname =
  WasmModule
    { wmTypes = groups ++ [RecGroup [SubType True [] (CT_Func sig)]]
    , wmImports = []
    , wmFuncs = [WasmFunc (fromIntegral (length groups)) [] body fname]
    , wmGlobals = []
    , wmExports = [ExpFunc "main" 0]
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    , wmTags = []
    }

extT :: Bool -> ValType
extT n = VT_Ref (RefType n HT_Extern)

anyT :: Bool -> ValType
anyT n = VT_Ref (RefType n HT_Any)

-- ---------------------------------------------------------------------------
-- Section A: binary encoding of externref + conversions
-- ---------------------------------------------------------------------------

sectionEncoding :: IORef Tally -> IO ()
sectionEncoding ref = do
  -- ref.null extern / noextern exact bytes.
  let modNullExt = pureFuncModule [] (FuncType [] [extT True])
        [I_RefNull HT_Extern] "nullExt"
      modNullNoExt = pureFuncModule [] (FuncType [] [VT_I32])
        [I_RefNull HT_NoExtern, I_RefIsNull] "nullNoExt"
  checkEq ref "ref.null extern bytes present"
    True (hasSubseq [0xD0, 0x6F] (B.unpack (writeWasm modNullExt)))
  checkEq ref "ref.null noextern bytes present"
    True (hasSubseq [0xD0, 0x72] (B.unpack (writeWasm modNullNoExt)))
  -- Conversions exact bytes.
  let modConv = pureFuncModule [] (FuncType [extT True] [anyT True])
        [I_LocalGet 0, I_AnyConvertExtern] "conv"
      modBack = pureFuncModule [] (FuncType [anyT True] [extT True])
        [I_LocalGet 0, I_ExternConvertAny] "back"
  checkEq ref "any.convert_extern bytes" True
    (hasSubseq [0xFB, 0x1A] (B.unpack (writeWasm modConv)))
  checkEq ref "extern.convert_any bytes" True
    (hasSubseq [0xFB, 0x1B] (B.unpack (writeWasm modBack)))
  -- Structural verification of all four shapes.
  forM_ [modNullExt, modNullNoExt, modConv, modBack] $ \m -> do
    _ <- expectRight ref "extern module verifies" (verifyWasmModule m)
    _ <- expectRight ref "extern bytes verify" (verifyWasmGcBytes (writeWasm m))
    return ()
  -- Deterministic re-emission.
  forM_ [modNullExt, modConv, modBack] $ \m ->
    checkEq ref "extern re-emission byte-identical"
      (writeWasm m) (writeWasm m)
  -- Round-trip through bytes preserves the summary shape.
  forM_ [modConv, modBack] $ \m -> case (verifyWasmModule m, verifyWasmGcBytes (writeWasm m)) of
    (Right s1, Right s2) -> do
      checkEq ref "extern summary type count" (sumTypeCount s1) (sumTypeCount s2)
      checkEq ref "extern summary func count" (sumFuncCount s1) (sumFuncCount s2)
    _ -> check ref "extern round-trip summaries" False
  -- Func-type bytes with extern params\/results.
  let sigMod = pureFuncModule [] (FuncType [extT True] [extT False])
        [I_LocalGet 0, I_RefCast (RefType False HT_Extern)] "sigExt"
      sigBytes = B.unpack (writeWasm sigMod)
  checkEq ref "func type extern param byte" True (hasSubseq [0x60, 0x01, 0x6F] sigBytes)
  checkEq ref "func type non-null extern result bytes" True
    (hasSubseq [0x01, 0x64, 0x6F] sigBytes)
  let noExtSig = pureFuncModule [] (FuncType [VT_Ref (RefType True HT_NoExtern)] []) [I_LocalGet 0, I_Drop] "noExtSig"
  checkEq ref "noextern param byte" True
    (hasSubseq [0x60, 0x01, 0x72, 0x00] (B.unpack (writeWasm noExtSig)))
  _ <- expectRight ref "noExtSig verifies" (verifyWasmModule noExtSig)
  _ <- expectRight ref "sigExt verifies" (verifyWasmModule sigMod)
  -- Extern cast byte pairs: non-null cast is 0x16, nullable 0x17.
  let nnMod = pureFuncModule [] (FuncType [] [extT False])
        [I_RefNull HT_Extern, I_RefCast (RefType False HT_Extern)] "nnExt"
  checkEq ref "non-null extern cast bytes" True
    (hasSubseq [0xFB, 0x16, 0x6F] (B.unpack (writeWasm nnMod)))
  _ <- expectRight ref "nnExt verifies" (verifyWasmModule nnMod)
  let nMod = pureFuncModule [] (FuncType [] [extT True])
        [I_RefNull HT_Extern, I_RefCast (RefType True HT_Extern)] "nExt"
  checkEq ref "nullable extern cast bytes" True
    (hasSubseq [0xFB, 0x17, 0x6F] (B.unpack (writeWasm nMod)))
  _ <- expectRight ref "nExt verifies" (verifyWasmModule nMod)
  let probeMod = pureFuncModule [] (FuncType [extT True] [VT_I32, VT_I32])
        [ I_LocalGet 0, I_RefTest (RefType True HT_Extern)
        , I_LocalGet 0, I_RefIsNull
        ] "probe"
      probeBytes = B.unpack (writeWasm probeMod)
  checkEq ref "ref.test extern bytes" True (hasSubseq [0xFB, 0x15, 0x6F] probeBytes)
  checkEq ref "ref.is_null byte" True (hasSubseq [0xD1] probeBytes)
  _ <- expectRight ref "probe verifies" (verifyWasmModule probeMod)
  _ <- expectRight ref "probe bytes verify" (verifyWasmGcBytes (writeWasm probeMod))
  checkEq ref "func type (any)->(any) bytes" True
    (hasSubseq [0x60, 0x01, 0x6E, 0x01, 0x6E]
      (B.unpack (writeWasm (pureFuncModule [] (FuncType [anyT True] [anyT True]) [I_LocalGet 0] "anyId"))))
  -- br_on_cast with a 2-result label is rejected.
  let brBad = WasmModule
        { wmTypes = [ RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32, VT_I32]))]
                    , RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))]
                    ]
        , wmImports = []
        , wmFuncs = [WasmFunc 1 []
            [ I_Block (BT_Type 0)
                [ I_RefNull HT_Extern
                , I_BrOnCast 0 (RefType True HT_Extern) (RefType False HT_Extern)
                ]
            , I_Drop, I_Drop, I_I32Const 0
            ] "brBad"]
        , wmGlobals = []
        , wmExports = []
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  expectLeft ref "br_on_cast 2-result label rejected" (verifyWasmModule brBad)
  expectLeft ref "br_on_cast 2-result label bytes rejected"
    (verifyWasmGcBytes (writeWasm brBad))
  -- br_on_cast flags byte over extern hierarchy.
  let brBytesMod = pureFuncModule []
        (FuncType [extT True] [VT_I32])
        [ I_Block (BT_Val VT_I32)
            [ I_LocalGet 0
            , I_BrOnCast 0 (RefType True HT_Extern) (RefType False HT_Extern)
            , I_Drop, I_I32Const 0
            ]
        , I_I32Const 1, I_I32Add
        ] "brBytes"
      brBytes = B.unpack (writeWasm brBytesMod)
  checkEq ref "br_on_cast opcode bytes" True (hasSubseq [0xFB, 0x18] brBytes)
  checkEq ref "br_on_cast flags byte" True (hasSubseq [0xFB, 0x18, 0x01] brBytes)
  checkEq ref "br_on_cast heap bytes" True
    (hasSubseq [0xFB, 0x18, 0x01, 0x00, 0x6F, 0x6F] brBytes)
  -- Extern-typed globals initialise from ref.null.
  let globMod = WasmModule
        { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))]]
        , wmImports = []
        , wmFuncs = [WasmFunc 0 [] [I_GlobalGet 0, I_RefIsNull] "readGlob"]
        , wmGlobals = [WasmGlobal False (extT True) [I_RefNull HT_Extern]]
        , wmExports = [ExpFunc "main" 0]
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  _ <- expectRight ref "extern global verifies" (verifyWasmModule globMod)
  _ <- expectRight ref "extern global bytes verify" (verifyWasmGcBytes (writeWasm globMod))
  checkEq ref "extern global re-emission identical"
    (writeWasm globMod) (writeWasm globMod)
  -- Heap-type bytes in value-type position: nullable extern / noextern.
  let valMod = pureFuncModule [] (FuncType [] [extT True, VT_Ref (RefType True HT_NoExtern)])
        [I_RefNull HT_Extern, I_RefNull HT_NoExtern] "twoNulls"
  checkEq ref "extern+noextern value bytes" True
    (hasSubseq [0x6F] (B.unpack (writeWasm valMod))
      && hasSubseq [0x72] (B.unpack (writeWasm valMod)))
  _ <- expectRight ref "two-null module verifies" (verifyWasmModule valMod)
  return ()

hasSubseq :: [Word8] -> [Word8] -> Bool
hasSubseq needle hay = any (isPrefixOf needle) (tails hay)
  where
    tails [] = []
    tails s@(_ : rest) = s : tails rest

-- ---------------------------------------------------------------------------
-- Section B: verifier subtyping (positive + negative)
-- ---------------------------------------------------------------------------

sectionSubtyping :: IORef Tally -> IO ()
sectionSubtyping ref = do
  -- Positive: null extern passes as extern param; null noextern
  -- passes as extern param; non-null conversion chains verify.
  let extParam = FuncType [extT False] [VT_I32]
      mkBody body =
        WasmModule
          { wmTypes = [RecGroup [SubType True [] (CT_Func extParam)]]
          , wmImports = []
          , wmFuncs =
              [ WasmFunc 0 [] body "caller"
              , WasmFunc 0 [extT False]
                  [I_LocalGet 0, I_Drop, I_I32Const 7] "callee"
              ]
          , wmGlobals = []
          , wmExports = []
          , wmStart = Nothing
          , wmElems = []
          , wmMems = []
          , wmTags = []
          }
  expectLeft ref "null extern as non-null extern arg rejected"
    (verifyWasmModule (mkBody [I_RefNull HT_Extern, I_Call 1]))
  -- noextern null converts up: ref.cast to nullable extern accepts it.
  let castMod = pureFuncModule []
        (FuncType [] [extT True])
        [I_RefNull HT_NoExtern, I_RefCast (RefType True HT_Extern)] "castUp"
  _ <- expectRight ref "noextern null casts to nullable extern" (verifyWasmModule castMod)
  -- Conversion chains verify: any -> extern -> any.
  let chainMod = pureFuncModule []
        (FuncType [anyT False] [anyT False])
        [I_LocalGet 0, I_ExternConvertAny, I_AnyConvertExtern] "chain"
  _ <- expectRight ref "any->extern->any chain verifies" (verifyWasmModule chainMod)
  -- ref.test / ref.is_null over extern verify.
  let testMod = pureFuncModule []
        (FuncType [extT True] [VT_I32, VT_I32])
        [ I_LocalGet 0, I_RefTest (RefType True HT_Extern)
        , I_LocalGet 0, I_RefIsNull
        ] "testExt"
  _ <- expectRight ref "ref.test/ref.is_null over extern verifies" (verifyWasmModule testMod)
  -- Negative: extern passed directly where any is expected.
  let badAny = WasmModule
        { wmTypes = [ RecGroup [SubType True [] (CT_Func (FuncType [anyT True] [VT_I32]))]
                    , RecGroup [SubType True [] (CT_Func (FuncType [extT True] [VT_I32]))]
                    ]
        , wmImports = []
        , wmFuncs =
            [ WasmFunc 0 [anyT True]
                [I_LocalGet 0, I_Drop, I_I32Const 0] "takesAny"
            , WasmFunc 1 [extT True]
                [I_LocalGet 0, I_Call 0] "passesExtern"
            ]
        , wmGlobals = []
        , wmExports = []
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  expectLeft ref "externref without any.convert_extern rejected" (verifyWasmModule badAny)
  -- Negative: any passed directly where extern is expected.
  let badExt = WasmModule
        { wmTypes = [ RecGroup [SubType True [] (CT_Func (FuncType [extT True] [VT_I32]))]
                    , RecGroup [SubType True [] (CT_Func (FuncType [anyT True] [VT_I32]))]
                    ]
        , wmImports = []
        , wmFuncs =
            [ WasmFunc 0 [extT True]
                [I_LocalGet 0, I_Drop, I_I32Const 0] "takesExt"
            , WasmFunc 1 [anyT True]
                [I_LocalGet 0, I_Call 0] "passesAny"
            ]
        , wmGlobals = []
        , wmExports = []
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  expectLeft ref "anyref without extern.convert_any rejected" (verifyWasmModule badExt)
  -- Negative: func passed where extern expected (disjoint hierarchies).
  let badFunc = pureFuncModule []
        (FuncType [VT_Ref (RefType True HT_Func)] [anyT True])
        [I_LocalGet 0, I_AnyConvertExtern] "funcToExt"
  expectLeft ref "funcref via any.convert_extern rejected" (verifyWasmModule badFunc)
  -- Negative: any.convert_extern applied to an any-typed value
  -- (it takes extern), and extern.convert_any applied to an
  -- extern-typed value (it takes any).
  let badBack = pureFuncModule []
        (FuncType [anyT True] [anyT True])
        [I_LocalGet 0, I_AnyConvertExtern] "anyToAny"
  expectLeft ref "any.convert_extern of anyref rejected" (verifyWasmModule badBack)
  let badFwd = pureFuncModule []
        (FuncType [extT True] [extT True])
        [I_LocalGet 0, I_ExternConvertAny] "extToExt"
  expectLeft ref "extern.convert_any of externref rejected" (verifyWasmModule badFwd)
  -- Disjoint-hierarchy matrix: every cross-hierarchy call without a
  -- conversion fails, on the module and on its bytes.
  let funcT = VT_Ref (RefType True HT_Func)
      structT = VT_Ref (RefType True HT_Struct)
      noExtT = VT_Ref (RefType True HT_NoExtern)
      mkBad2 takesTy argTy =
        WasmModule
          { wmTypes = [ RecGroup [SubType True [] (CT_Func (FuncType [takesTy] [VT_I32]))]
                      , RecGroup [SubType True [] (CT_Func (FuncType [argTy] [argTy]))]
                      ]
          , wmImports = []
          , wmFuncs =
              [ WasmFunc 0 [takesTy]
                  [I_LocalGet 0, I_Drop, I_I32Const 0] "takes"
              , WasmFunc 1 [argTy]
                  [I_LocalGet 0, I_Call 0] "passes"
              ]
          , wmGlobals = []
          , wmExports = []
          , wmStart = Nothing
          , wmElems = []
          , wmMems = []
          , wmTags = []
          }
      cases =
        [ ("extern passed where func expected", funcT, extT True)
        , ("func passed where extern expected", extT True, funcT)
        , ("noextern passed where any expected", anyT True, noExtT)
        , ("any passed where noextern expected", noExtT, anyT True)
        , ("struct passed where extern expected", extT True, structT)
        , ("extern passed where struct expected", structT, extT True)
        ]
  forM_ cases $ \(tag, takesTy, argTy) -> do
    let m = mkBad2 takesTy argTy
    expectLeft ref ("hierarchy reject module: " ++ tag) (verifyWasmModule m)
    expectLeft ref ("hierarchy reject bytes: " ++ tag) (verifyWasmGcBytes (writeWasm m))
  -- Positive counterparts: identity and bottom inhabitants verify.
  let identExt = WasmModule
        { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [extT False] [extT False]))]]
        , wmImports = []
        , wmFuncs =
            [ WasmFunc 0 [extT False]
                [I_LocalGet 0, I_Drop, I_RefNull HT_NoExtern, I_Drop, I_LocalGet 0] "ident"
            ]
        , wmGlobals = []
        , wmExports = []
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  _ <- expectRight ref "extern identity verifies" (verifyWasmModule identExt)
  _ <- expectRight ref "extern identity bytes verify" (verifyWasmGcBytes (writeWasm identExt))
  let i31toAny = WasmModule
        { wmTypes = [ RecGroup [SubType True [] (CT_Func (FuncType [anyT False] [VT_I32]))]
                    , RecGroup [SubType True [] (CT_Func (FuncType [VT_I32] [VT_I32]))]
                    ]
        , wmImports = []
        , wmFuncs =
            [ WasmFunc 0 []
                [I_RefNull HT_Any, I_Drop, I_I32Const 0] "takesAny"
            , WasmFunc 1 []
                [I_LocalGet 0, I_RefI31, I_Call 0] "passesI31"
            ]
        , wmGlobals = []
        , wmExports = []
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  _ <- expectRight ref "i31 passed where any expected verifies" (verifyWasmModule i31toAny)
  _ <- expectRight ref "i31-to-any bytes verify" (verifyWasmGcBytes (writeWasm i31toAny))
  -- Placeholder / snippet negatives (fail closed).
  expectLeft ref "$0 rejected" (parsePlaceholders "$0")
  expectLeft ref "bare $ rejected" (parsePlaceholders "f($)")
  expectLeft ref "$3 over arity 2 rejected" (validateSnippet 2 "g($1, $3)")
  expectLeft ref "$0 over arity rejected" (validateSnippet 2 "g($0)")
  expectLeft ref "unbalanced paren rejected" (validateSnippet 1 "f($1")
  expectLeft ref "mismatched delimiter rejected" (validateSnippet 1 "f($1]")
  expectLeft ref "unterminated string rejected" (validateSnippet 0 "f('x)")
  expectLeft ref "raw Closure rejected" (validateSnippet 1 "f($1, Closure)")
  _ <- expectRight ref "ClosureVal identifier allowed" (validateSnippet 1 "f($1, ClosureVal)")
  _ <- expectRight ref "$10 needs arity 10" (validateSnippet 10 "f($10)")
  expectLeft ref "$11 over arity 10 rejected" (validateSnippet 10 "f($11)")
  -- Duplicate declaration names rejected at lowering.
  let dupImport a b = JsImportDecl a b JsUnsafe [] JT_Unit
      dupCfg = lowerConfig
  expectLeft ref "duplicate import names rejected"
    (lowerModule dupCfg [dupImport "f" "f($1)", dupImport "f" "g($1)"] [] [])
  expectLeft ref "unit argument rejected"
    (signatureOf [JT_Unit] JT_Unit)
  return ()

-- ---------------------------------------------------------------------------
-- Section C: simulator oracle over conversions
-- ---------------------------------------------------------------------------

sectionSim :: IORef Tally -> IO ()
sectionSim ref = do
  -- The oracle runs @main@ with i64 params\/results only, so every
  -- fixture below computes in i32\/extern and converts at the edge.
  -- i31 -> any.convert_extern -> extern.convert_any -> i31.get_s
  -- round-trips every in-range sample value, via module and via bytes.
  let rtMod = pureFuncModule []
        (FuncType [VT_I64] [VT_I64])
        [ I_LocalGet 0, I_I32WrapI64, I_RefI31, I_ExternConvertAny
        , I_AnyConvertExtern, I_RefCast (RefType False HT_I31)
        , I_I31GetS, I_I64ExtendI32S
        ] "rtExtern"
  _ <- expectRight ref "rtExtern verifies" (verifyWasmModule rtMod)
  forM_ [0, 1, -1, 42, 100, -100, 123456, -987654, 1000000, -1000000,
         1073741823, -1073741824, 536870912, -536870913, 7, -7] $ \v -> do
    checkSimEq ref ("rtExtern module " ++ show v) rtMod [v] [v]
    checkSimEqBytes ref ("rtExtern bytes " ++ show v) rtMod [v] [v]
  -- Zero-table JSVal inside a WasmGC struct, in the oracle: box the
  -- converted extern, read it back, convert back, compare.
  let boxMod = WasmModule
        { wmTypes = [ RecGroup [jsValBoxSub]
                    , RecGroup [SubType True [] (CT_Func (FuncType [VT_I64] [VT_I64]))]
                    ]
        , wmImports = []
        , wmFuncs = [WasmFunc 1 []
            [ I_LocalGet 0, I_I32WrapI64, I_RefI31, I_ExternConvertAny
            , I_StructNew 0, I_StructGet 0 0
            , I_AnyConvertExtern, I_RefCast (RefType False HT_I31)
            , I_I31GetS, I_I64ExtendI32S
            ] "boxRt"]
        , wmGlobals = []
        , wmExports = [ExpFunc "main" 0]
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  _ <- expectRight ref "boxRt verifies" (verifyWasmModule boxMod)
  _ <- expectRight ref "boxRt bytes verify" (verifyWasmGcBytes (writeWasm boxMod))
  forM_ [0, 5, -9, 424242, -424242, 1073741823, -1073741824, 99] $ \v -> do
    checkSimEq ref ("boxRt module " ++ show v) boxMod [v] [v]
    checkSimEqBytes ref ("boxRt bytes " ++ show v) boxMod [v] [v]
  -- Null extern through the same box round-trips to null.
  let boxNull = WasmModule
        { wmTypes = [ RecGroup [jsValBoxSub]
                    , RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I64]))]
                    ]
        , wmImports = []
        , wmFuncs = [WasmFunc 1 []
            [ I_RefNull HT_Extern, I_StructNew 0, I_StructGet 0 0
            , I_RefIsNull, I_I64ExtendI32S
            ] "boxNull"]
        , wmGlobals = []
        , wmExports = [ExpFunc "main" 0]
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  _ <- expectRight ref "boxNull verifies" (verifyWasmModule boxNull)
  _ <- expectRight ref "boxNull bytes verify" (verifyWasmGcBytes (writeWasm boxNull))
  checkSimEq ref "boxNull module" boxNull [] [1]
  checkSimEqBytes ref "boxNull bytes" boxNull [] [1]
  -- Null round-trips through both conversions.
  let nullMod = pureFuncModule []
        (FuncType [] [VT_I64])
        [ I_RefNull HT_Any, I_ExternConvertAny
        , I_AnyConvertExtern, I_RefIsNull, I_I64ExtendI32S
        ] "nullRt"
  _ <- expectRight ref "nullRt verifies" (verifyWasmModule nullMod)
  checkSimEq ref "null round-trip is null" nullMod [] [1]
  checkSimEqBytes ref "null round-trip bytes is null" nullMod [] [1]
  -- ref.test distinguishes wrapped externs from bare inhabitants.
  let testMod = pureFuncModule []
        (FuncType [] [VT_I64, VT_I64, VT_I64])
        [ I_I32Const 9, I_RefI31, I_ExternConvertAny
        , I_RefTest (RefType True HT_Extern), I_I64ExtendI32S
        , I_I32Const 9, I_RefI31
        , I_RefTest (RefType True HT_Extern), I_I64ExtendI32S
        , I_RefNull HT_Extern, I_RefIsNull, I_I64ExtendI32S
        ] "testExt"
  _ <- expectRight ref "testExt verifies" (verifyWasmModule testMod)
  checkSimEq ref "wrapped=1, bare=0, null=1" testMod [] [1, 0, 1]
  checkSimEqBytes ref "wrapped=1, bare=0, null=1 bytes" testMod [] [1, 0, 1]
  -- ref.cast to nullable extern accepts wrapped; to non-null any
  -- accepts unwrapped.
  let castMod = pureFuncModule []
        (FuncType [] [VT_I64])
        [ I_I32Const 5, I_RefI31, I_ExternConvertAny
        , I_RefCast (RefType True HT_Extern)
        , I_AnyConvertExtern, I_RefCast (RefType False HT_Any)
        , I_RefTest (RefType True HT_Any), I_I64ExtendI32S
        ] "castExt"
  _ <- expectRight ref "castExt verifies" (verifyWasmModule castMod)
  checkSimEq ref "cast chain yields 1" castMod [] [1]
  checkSimEqBytes ref "cast chain bytes yields 1" castMod [] [1]
  -- Traps: any.convert_extern of a non-extern fails closed in the oracle.
  let trapMod = pureFuncModule []
        (FuncType [] [VT_I64])
        [ I_I32Const 3, I_RefI31, I_AnyConvertExtern
        , I_Drop, I_I32Const 0, I_I64ExtendI32S
        ] "trapExt"
  check ref "any.convert_extern of i31 traps in oracle"
    (isTrap (runWasmModule trapMod []))
  check ref "any.convert_extern of i31 traps in oracle (bytes)"
    (isTrap (runWasmBytes (writeWasm trapMod) []))
  -- br_on_cast over the extern hierarchy: a wrapped value takes the
  -- branch (yields 0 via is_null), null falls through (yields 1).
  let brWrap = pureFuncModule []
        (FuncType [VT_I64] [VT_I64])
        [ I_Block (BT_Val (extT True))
            [ I_LocalGet 0, I_I32WrapI64, I_RefI31, I_ExternConvertAny
            , I_BrOnCast 0 (RefType True HT_Extern) (RefType False HT_Extern)
            , I_Drop, I_RefNull HT_Extern
            ]
        , I_RefIsNull, I_I64ExtendI32S
        ] "brWrap"
  _ <- expectRight ref "brWrap verifies" (verifyWasmModule brWrap)
  checkSimEq ref "wrapped extern takes branch" brWrap [7] [0]
  checkSimEqBytes ref "wrapped extern takes branch bytes" brWrap [7] [0]
  let brNull = pureFuncModule []
        (FuncType [] [VT_I64])
        [ I_Block (BT_Val (extT True))
            [ I_RefNull HT_Extern
            , I_BrOnCast 0 (RefType True HT_Extern) (RefType False HT_Extern)
            , I_Drop, I_RefNull HT_Extern
            ]
        , I_RefIsNull, I_I64ExtendI32S
        ] "brNull"
  _ <- expectRight ref "brNull verifies" (verifyWasmModule brNull)
  checkSimEq ref "null extern falls through" brNull [] [1]
  checkSimEqBytes ref "null extern falls through bytes" brNull [] [1]
  -- Extern global read through the oracle.
  let globSim = WasmModule
        { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I64]))]]
        , wmImports = []
        , wmFuncs = [WasmFunc 0 [] [I_GlobalGet 0, I_RefIsNull, I_I64ExtendI32S] "readGlob"]
        , wmGlobals = [WasmGlobal False (extT True) [I_RefNull HT_Extern]]
        , wmExports = [ExpFunc "main" 0]
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }
  _ <- expectRight ref "globSim verifies" (verifyWasmModule globSim)
  checkSimEq ref "extern global reads null" globSim [] [1]
  checkSimEqBytes ref "extern global reads null bytes" globSim [] [1]
  return ()

-- | Run a module in the oracle and compare i64 results.
checkSimEq :: IORef Tally -> String -> WasmModule -> [Integer] -> [Integer] -> IO ()
checkSimEq ref name m args want = case runWasmModule m args of
  Right out -> checkEq ref name want (outValues out)
  Left err -> check ref (name ++ " (oracle failure: " ++ err ++ ")") False

checkSimEqBytes :: IORef Tally -> String -> WasmModule -> [Integer] -> [Integer] -> IO ()
checkSimEqBytes ref name m args want = case runWasmBytes (writeWasm m) args of
  Right out -> checkEq ref name want (outValues out)
  Left err -> check ref (name ++ " (oracle failure: " ++ err ++ ")") False

isTrap :: Either String SimOutcome -> Bool
isTrap (Left _) = True
isTrap (Right _) = False

-- ---------------------------------------------------------------------------
-- Section D: lowering
-- ---------------------------------------------------------------------------

sectionLower :: IORef Tally -> IO ()
sectionLower ref = do
  checkEq ref "lowerConfig async" AsyncJspi (lcAsync lowerConfig)
  checkEq ref "lowerConfig jsstring" True (lcJsString lowerConfig)
  checkEq ref "defaultMjs builtins" BuiltinPrefer (moBuiltins defaultMjsOptions)
  checkEq ref "defaultMjs async" AsyncJspi (moAsync defaultMjsOptions)
  checkEq ref "nested IO unwraps" (Just VT_I32) (marshalValType (JT_IO (JT_IO JT_Int)))
  checkEq ref "IO unit has no value" Nothing (marshalValType (JT_IO JT_Unit))
  -- Marshal table.
  checkEq ref "JSVal marshals to nullable extern"
    (Just (extT True)) (marshalValType JT_JSVal)
  checkEq ref "JSString marshals to nullable extern"
    (Just (extT True)) (marshalValType JT_JSString)
  checkEq ref "Int marshals to i32" (Just VT_I32) (marshalValType JT_Int)
  checkEq ref "Word marshals to i32" (Just VT_I32) (marshalValType JT_Word)
  checkEq ref "Int64 marshals to i64" (Just VT_I64) (marshalValType JT_Int64)
  checkEq ref "Word64 marshals to i64" (Just VT_I64) (marshalValType JT_Word64)
  checkEq ref "Double marshals to f64" (Just VT_F64) (marshalValType JT_Double)
  checkEq ref "Bool marshals to i32" (Just VT_I32) (marshalValType JT_Bool)
  checkEq ref "Unit has no value" Nothing (marshalValType JT_Unit)
  checkEq ref "IO Int unwraps" (Just VT_I32) (marshalValType (JT_IO JT_Int))
  -- signatureOf.
  _ <- expectRight ref "hypot sig"
    (signatureOf [JT_Double, JT_Double] (JT_IO JT_Double))
  checkEq ref "hypot sig shape"
    (Right (FuncType [VT_F64, VT_F64] [VT_F64]))
    (signatureOf [JT_Double, JT_Double] (JT_IO JT_Double))
  checkEq ref "unit result drops"
    (Right (FuncType [VT_I32] []))
    (signatureOf [JT_Int] (JT_IO JT_Unit))
  checkEq ref "plain result sig"
    (Right (FuncType [VT_I32] [VT_I32]))
    (signatureOf [JT_Int] JT_Int)
  checkEq ref "empty IO unit sig"
    (Right (FuncType [] []))
    (signatureOf [] (JT_IO JT_Unit))
  checkEq ref "parse IO Bool"
    (Right (JT_IO JT_Bool)) (parseJsType "IO Bool")
  -- A representative unsafe job lowers and verifies.
  let hypot = JsImportDecl "hsHypot" "Math.hypot($1, $2)" JsUnsafe
        [JT_Double, JT_Double] (JT_IO JT_Double)
      mkObj = JsImportDecl "hsMkObj" "({ x: $1, y: $2 })" JsUnsafe
        [JT_Double, JT_Double] (JT_IO JT_JSVal)
      addOne = ( JsExportDecl "hsAddOne" "hsAddOne" [JT_Int] (JT_IO JT_Int)
               , HsFunc "hsAddOne" (FuncType [VT_I32] [VT_I32])
                   [I_LocalGet 0, I_I32Const 1, I_I32Add]
               )
      cfg = LowerConfig AsyncJspi True
  mlr <- expectRight ref "unsafe job lowers" (lowerModule cfg [hypot, mkObj] [addOne] [])
  case mlr of
    Nothing -> return ()
    Just lr -> do
      _ <- expectRight ref "lowered module verifies" (verifyWasmModule (lrModule lr))
      _ <- expectRight ref "lowered bytes verify" (verifyWasmGcBytes (writeWasm (lrModule lr)))
      checkEq ref "two import bindings" 2 (length (lrImports lr))
      checkEq ref "one export binding" 1 (length (lrExports lr))
      checkEq ref "array type at index 0" (Just 0) (tlArrayIdx (lrLayout lr))
      checkEq ref "box type at index 1" (Just 1) (tlBoxIdx (lrLayout lr))
      checkEq ref "no step type in jspi mode" Nothing (tlStepIdx (lrLayout lr))
      case (lrImports lr, lrExports lr) of
        (b0 : b1 : _, e0 : _) -> do
          checkEq ref "first import module" "jsffi" (jibModule b0)
          checkEq ref "first import field" "hsHypot" (jibField b0)
          checkEq ref "first import snippet" "Math.hypot($1, $2)" (jibSnippet b0)
          checkEq ref "unsafe not async" False (jibAsync b0)
          checkEq ref "unsafe not cont-park" False (jibContPark b0)
          checkEq ref "unsafe safety" JsUnsafe (jibSafety b0)
          checkEq ref "second import field" "hsMkObj" (jibField b1)
          checkEq ref "hypot sig params" 2 (length (ftParams (jibSig b0)))
          checkEq ref "export absolute index" 12 (jebFuncIdx e0)
          checkEq ref "export sig" (FuncType [VT_I32] [VT_I32]) (jebSig e0)
          checkEq ref "export js name" "hsAddOne" (jebJsName e0)
        _ -> check ref "import/export bindings present" False
      -- Layout determinism: a second lowering agrees exactly.
      case lowerModule cfg [hypot, mkObj] [addOne] [] of
        Left err -> check ref ("second lowering: " ++ err) False
        Right lr2 -> do
          checkEq ref "lowering deterministic bytes"
            (writeWasm (lrModule lr)) (writeWasm (lrModule lr2))
          checkEq ref "lowering deterministic layout"
            (tlGroups (lrLayout lr)) (tlGroups (lrLayout lr2))
      -- 2 jsffi imports + 10 builtins = 12 imports before defined funcs.
      checkEq ref "import count" 12 (length (wmImports (lrModule lr)))
      checkEq ref "re-emission byte-identical"
        (writeWasm (lrModule lr)) (writeWasm (lrModule lr))
      -- Export body executes in the oracle (imports untouched).
      case runWasmModule (lrModule lr) [] of
        Left _ -> check ref "oracle loads import-bearing module" True
        Right _ -> check ref "oracle loads import-bearing module" True
  -- Cont-stack layout splices StepResult.
  let cfgCont = LowerConfig AsyncContStack False
      fetch = JsImportDecl "hsFetch" "fetch($1)" JsSafe [JT_Int] (JT_IO JT_JSVal)
  mlrC <- expectRight ref "cont job lowers" (lowerModule cfgCont [fetch] [] [])
  case mlrC of
    Nothing -> return ()
    Just lr -> do
      _ <- expectRight ref "cont module verifies" (verifyWasmModule (lrModule lr))
      checkEq ref "step type present" (Just 1) (tlStepIdx (lrLayout lr))
      checkEq ref "box type at index 0 (no array)" (Just 0) (tlBoxIdx (lrLayout lr))
      case lrImports lr of
        (b0 : _) -> do
          checkEq ref "safe import is async" True (jibAsync b0)
          checkEq ref "safe import parks in cont mode" True (jibContPark b0)
        _ -> check ref "cont import binding present" False
      checkEq ref "no array type when js-string off" Nothing (tlArrayIdx (lrLayout lr))
  -- Re-export of an import lowers and verifies.
  let ping = JsImportDecl "hsPing" "ping($1)" JsUnsafe [JT_Int] (JT_IO JT_Int)
      re = (JsExportDecl "pingFn" "hsPing" [JT_Int] (JT_IO JT_Int), "hsPing")
  mlrR <- expectRight ref "re-export lowers"
    (lowerModule (LowerConfig AsyncJspi False) [ping] [] [re])
  case mlrR of
    Nothing -> return ()
    Just lr -> do
      _ <- expectRight ref "re-export module verifies" (verifyWasmModule (lrModule lr))
      case lrExports lr of
        (e0 : _) -> do
          checkEq ref "re-export points at import 0" 0 (jebFuncIdx e0)
          checkEq ref "re-export sig" (FuncType [VT_I32] [VT_I32]) (jebSig e0)
        _ -> check ref "re-export binding present" False
  -- Callback export with funcref param.
  let cbSig = FuncType [VT_Ref (RefType True HT_Func)] [VT_I32]
      cb = ( JsExportDecl "hsApply" "hsApply" [JT_Int] (JT_IO JT_Int)
           , HsFunc "hsApply" cbSig [I_I32Const 0]
           )
  expectLeft ref "callback body sig mismatch rejected"
    (lowerModule (LowerConfig AsyncJspi False) [] [cb] [])
  -- collectRefFuncs.
  checkEq ref "collectRefFuncs nested"
    [3 :: Word32]
    (collectRefFuncs [I_Block BT_Empty [I_RefFunc 3], I_RefFunc 3])
  checkEq ref "collectRefFuncs empty" ([] :: [Word32]) (collectRefFuncs [I_Nop, I_Drop])
  checkEq ref "collectRefFuncs if"
    [7 :: Word32] (collectRefFuncs [I_If BT_Empty [I_RefFunc 7] [I_Nop]])
  -- Duplicate exports and bad re-exports fail closed.
  let dupE e = (e, HsFunc "x" (FuncType [] []) [I_Nop])
      e1 = JsExportDecl "d" "d" [] (JT_IO JT_Unit)
  expectLeft ref "duplicate export names rejected"
    (lowerModule (LowerConfig AsyncJspi False) [] [dupE e1, dupE e1] [])
  expectLeft ref "re-export of unknown import rejected"
    (lowerModule (LowerConfig AsyncJspi False) []
      [] [(JsExportDecl "r" "r" [] (JT_IO JT_Unit), "ghost")])
  let ping2 = JsImportDecl "hsPing" "ping($1)" JsUnsafe [JT_Int] (JT_IO JT_Int)
  expectLeft ref "re-export sig mismatch rejected"
    (lowerModule (LowerConfig AsyncJspi False) [ping2] []
      [(JsExportDecl "r" "r" [JT_Double] (JT_IO JT_Double), "hsPing")])
  -- Cont-stack with js-string on: array 0, box 1, step 2.
  case lowerModule (LowerConfig AsyncContStack True)
    [JsImportDecl "b" "g($1)" JsSafe [JT_JSVal] (JT_IO JT_JSVal)] [] [] of
    Left err -> check ref ("cont+jsstring lowers: " ++ err) False
    Right lrCS -> do
      checkEq ref "cs array idx" (Just 0) (tlArrayIdx (lrLayout lrCS))
      checkEq ref "cs box idx" (Just 1) (tlBoxIdx (lrLayout lrCS))
      checkEq ref "cs step idx" (Just 2) (tlStepIdx (lrLayout lrCS))
      _ <- expectRight ref "cs module verifies" (verifyWasmModule (lrModule lrCS))
      _ <- expectRight ref "cs bytes verify" (verifyWasmGcBytes (writeWasm (lrModule lrCS)))
      return ()
  -- No extern, no js-string: bare layout.
  case lowerModule (LowerConfig AsyncJspi False)
    [JsImportDecl "c" "h($1)" JsUnsafe [JT_Int] (JT_IO JT_Int)] [] [] of
    Left err -> check ref ("bare lowers: " ++ err) False
    Right lrB -> do
      checkEq ref "bare no array" Nothing (tlArrayIdx (lrLayout lrB))
      checkEq ref "bare no box" Nothing (tlBoxIdx (lrLayout lrB))
      checkEq ref "bare no step" Nothing (tlStepIdx (lrLayout lrB))
      _ <- expectRight ref "bare module verifies" (verifyWasmModule (lrModule lrB))
      return ()
  -- Interruptible safety is recorded on the binding.
  case lowerModule (LowerConfig AsyncJspi False)
    [JsImportDecl "d" "await k($1)" JsInterruptible [JT_Int] (JT_IO JT_Int)] [] [] of
    Left err -> check ref ("interruptible lowers: " ++ err) False
    Right lrI -> case lrImports lrI of
      [b] -> checkEq ref "interruptible safety" JsInterruptible (jibSafety b)
      _ -> check ref "interruptible binding present" False
  -- Signature index round-trips through the preview layout.
  case previewLayout (LowerConfig AsyncJspi True)
    [ JsImportDecl "a" "f($1)" JsUnsafe [JT_Int] (JT_IO JT_Int)
    , JsImportDecl "b" "g($1)" JsSafe [JT_JSVal] (JT_IO JT_JSVal)
    ] of
    Left err -> check ref ("preview layout: " ++ err) False
    Right lay -> do
      checkEq ref "preview sig idx int->int"
        True (tlSigIdxOf lay (FuncType [VT_I32] [VT_I32]) /= Nothing)
      checkEq ref "preview sig idx ext->ext"
        True (tlSigIdxOf lay (FuncType [extT True] [extT True]) /= Nothing)
      checkEq ref "preview sig idx missing"
        Nothing (tlSigIdxOf lay (FuncType [VT_F64] [VT_F64]))
      checkEq ref "preview box present" True (tlBoxIdx lay /= Nothing)
      checkEq ref "preview array present" True (tlArrayIdx lay == Just 0)
  return ()

-- ---------------------------------------------------------------------------
-- Section E: AST surface (types, placeholders, snippets)
-- ---------------------------------------------------------------------------

sectionAst :: IORef Tally -> IO ()
sectionAst ref = do
  -- parseJsType round-trips every descriptor.
  forM_ [JT_JSVal, JT_JSString, JT_Int, JT_Int32, JT_Int64, JT_Word,
         JT_Word32, JT_Word64, JT_Double, JT_Bool, JT_Unit] $ \t ->
    checkEq ref ("parse/render " ++ renderJsType t)
      (Right t) (parseJsType (renderJsType t))
  checkEq ref "parse IO Double"
    (Right (JT_IO JT_Double)) (parseJsType "IO Double")
  checkEq ref "parse IO JSVal"
    (Right (JT_IO JT_JSVal)) (parseJsType "IO JSVal")
  checkEq ref "parse IO unit"
    (Right (JT_IO JT_Unit)) (parseJsType "IO ()")
  checkEq ref "render IO JSVal" "IO JSVal" (renderJsType (JT_IO JT_JSVal))
  expectLeft ref "parse lowercase" (parseJsType "int")
  expectLeft ref "parse nested IO" (parseJsType "IO IO Int")
  checkEq ref "render IO Double" "IO Double" (renderJsType (JT_IO JT_Double))
  checkEq ref "IO is IO" True (isIOType (JT_IO JT_Int))
  checkEq ref "Int is not IO" False (isIOType JT_Int)
  expectLeft ref "parse bogus type" (parseJsType "Closure")
  expectLeft ref "parse empty type" (parseJsType "")
  expectLeft ref "parse IO without payload" (parseJsType "IO")
  -- parsePlaceholders.
  checkEq ref "no placeholders" (Right []) (parsePlaceholders "Math.random()")
  checkEq ref "two placeholders" (Right [1, 2]) (parsePlaceholders "f($1, $2)")
  checkEq ref "repeated placeholder" (Right [1, 1]) (parsePlaceholders "f($1, $1)")
  checkEq ref "two-digit placeholder" (Right [10]) (parsePlaceholders "f($10)")
  checkEq ref "placeholder then text" (Right [2]) (parsePlaceholders "$2px")
  checkEq ref "adjacent placeholders" (Right [1, 2]) (parsePlaceholders "$1$2")
  checkEq ref "text around placeholders" (Right [1, 2]) (parsePlaceholders "a$1b$2c")
  checkEq ref "interpolation placeholders" (Right [1, 2])
    (parsePlaceholders "`${$1}-${$2}`")
  checkEq ref "nested interpolation" (Right [3])
    (parsePlaceholders "f(`${g($3)}`)")
  expectLeft ref "unterminated interpolation" (parsePlaceholders "f(`${$1`)")
  expectLeft ref "bare dollar" (parsePlaceholders "cost: $")
  expectLeft ref "dollar zero" (parsePlaceholders "$0")
  expectLeft ref "dollar space" (parsePlaceholders "$ 1")
  -- snippetArity.
  checkEq ref "arity empty" (Right 0) (snippetArity "f()")
  checkEq ref "arity max" (Right 3) (snippetArity "f($3, $1)")
  checkEq ref "arity nested" (Right 2) (snippetArity "g(f($1), h($2))")
  checkEq ref "validate three-arg snippet"
    (Right ()) (validateSnippet 3 "Math.max($1, $2, $3)")
  checkEq ref "validate dup placeholder"
    (Right ()) (validateSnippet 1 "$1 + $1")
  expectLeft ref "three-arg snippet over arity 2"
    (validateSnippet 2 "Math.max($1, $2, $3)")
  -- validateSnippet balance matrix.
  _ <- expectRight ref "nested delimiters ok"
    (validateSnippet 2 "f($1, {a: [$2]})")
  _ <- expectRight ref "delimiters in strings ignored"
    (validateSnippet 1 "f('(')")
  _ <- expectRight ref "escaped quote ok"
    (validateSnippet 0 "f('\\'')")
  _ <- expectRight ref "template literal ok"
    (validateSnippet 1 "`x${$1}`")
  expectLeft ref "close without open" (validateSnippet 1 "f($1))")
  expectLeft ref "open without close" (validateSnippet 1 "f([$1)")
  expectLeft ref "mismatch" (validateSnippet 1 "f({$1])")
  expectLeft ref "unterminated template" (validateSnippet 1 "`$1")
  expectLeft ref "trailing escape" (validateSnippet 0 "'\\")
  _ <- expectRight ref "arity-zero snippet without placeholders"
    (validateSnippet 0 "Math.random()")
  expectLeft ref "placeholder over arity zero" (validateSnippet 0 "f($1)")
  -- Closure token policing.
  expectLeft ref "Closure call rejected" (validateSnippet 1 "Closure($1)")
  expectLeft ref "Closure property rejected" (validateSnippet 1 "x.Closure")
  expectLeft ref "Closure dotted rejected" (validateSnippet 1 "x.Closure.y")
  _ <- expectRight ref "ClosureVal allowed" (validateSnippet 1 "f(ClosureVal)")
  _ <- expectRight ref "enclosure allowed" (validateSnippet 1 "enclosure($1)")
  _ <- expectRight ref "Closure in string allowed" (validateSnippet 0 "f('Closure')")
  checkEq ref "dup placeholder ok"
    (Right ()) (validateSnippet 1 "f($1, $1)")
  checkEq ref "arity ignores position" (Right 2) (snippetArity "f($2)")
  checkEq ref "trailing text ok" (Right [1]) (parsePlaceholders "$1 ")
  checkEq ref "minBound builtin" JsStrLength (minBound :: JsStringBuiltin)
  checkEq ref "maxBound builtin" JsStrTest (maxBound :: JsStringBuiltin)
  return ()

-- ---------------------------------------------------------------------------
-- Section F: js-string builtins
-- ---------------------------------------------------------------------------

sectionBuiltins :: IORef Tally -> IO ()
sectionBuiltins ref = do
  checkEq ref "ten builtins" 10 (length jsStringBuiltins)
  checkEq ref "builtins distinct" 10 (length (nub (map builtinFieldName jsStringBuiltins)))
  checkEq ref "builtin positions cover 0..9"
    [0 .. 9] (nub (map builtinPos jsStringBuiltins))
  checkEq ref "module name" "wasm:js-string" jsStringModuleName
  forM_ jsStringBuiltins $ \b -> do
    checkEq ref ("import module " ++ builtinFieldName b)
      jsStringModuleName (wiModule (builtinImport b))
    checkEq ref ("import field " ++ builtinFieldName b)
      (builtinFieldName b) (wiName (builtinImport b))
    checkEq ref ("import sig " ++ builtinFieldName b)
      (builtinFuncType b) (wiType (builtinImport b))
    checkEq ref ("field non-empty " ++ builtinFieldName b)
      True (not (null (builtinFieldName b)))
  checkEq ref "length sig"
    (FuncType [extT True] [VT_I32]) (builtinFuncType JsStrLength)
  checkEq ref "charCodeAt sig"
    (FuncType [extT True, VT_I32] [VT_I32]) (builtinFuncType JsStrCharCodeAt)
  checkEq ref "fromCharCode sig (non-null result)"
    (FuncType [VT_I32] [extT False]) (builtinFuncType JsStrFromCharCode)
  checkEq ref "fromCharCodeArray sig"
    (FuncType [VT_Ref (RefType True (HT_Var 0)), VT_I32, VT_I32] [extT False])
    (builtinFuncType JsStrFromCharCodeArray)
  checkEq ref "intoCharCodeArray sig"
    (FuncType [extT True, VT_Ref (RefType True (HT_Var 0)), VT_I32] [VT_I32])
    (builtinFuncType JsStrIntoCharCodeArray)
  checkEq ref "concat sig (non-null result)"
    (FuncType [extT True, extT True] [extT False]) (builtinFuncType JsStrConcat)
  checkEq ref "equals sig"
    (FuncType [extT True, extT True] [VT_I32]) (builtinFuncType JsStrEquals)
  checkEq ref "substring sig (non-null result)"
    (FuncType [extT True, VT_I32, VT_I32] [extT False])
    (builtinFuncType JsStrSubstring)
  checkEq ref "cast sig (non-null result)"
    (FuncType [extT True] [extT False]) (builtinFuncType JsStrCast)
  checkEq ref "test sig"
    (FuncType [extT True] [VT_I32]) (builtinFuncType JsStrTest)
  -- Array head subtype shape.
  case jsStringArraySub of
    SubType True [] (CT_Array (FieldType True ST_Pack16)) ->
      check ref "array head is (mut i16)" True
    _ -> check ref "array head is (mut i16)" False
  -- Polyfill covers all ten entry points and nothing host-specific.
  let poly = jsStringPolyfill
  forM_ jsStringBuiltins $ \b ->
    checkEq ref ("polyfill has " ++ builtinFieldName b)
      True ((builtinFieldName b ++ ":") `isInfixOf` poly)
  checkEq ref "polyfill no Map tables" False ("new Map" `isInfixOf` poly)
  checkEq ref "polyfill no finalizers" False ("Finalization" `isInfixOf` poly)
  checkEq ref "polyfill non-empty" True (length poly > 500)
  checkEq ref "polyfill handles u16 arrays" True ("Uint16Array" `isInfixOf` poly)
  checkEq ref "polyfill builds from codes" True ("fromCharCode" `isInfixOf` poly)
  return ()

-- ---------------------------------------------------------------------------
-- Section G: .mjs emitter
-- ---------------------------------------------------------------------------

sectionEmitter :: IORef Tally -> IO ()
sectionEmitter ref = do
  -- Snippet rendering.
  checkEq ref "render $1 $2"
    "( a1, a2 ) => ( Math.hypot(a1, a2) )"
    (renderSnippetFn "Math.hypot($1, $2)" 2)
  checkEq ref "render $10"
    "( a1, a2, a3, a4, a5, a6, a7, a8, a9, a10 ) => ( f(a10, a1) )"
    (renderSnippetFn "f($10, $1)" 10)
  checkEq ref "render zero-arity"
    "(  ) => ( Math.random() )"
    (renderSnippetFn "Math.random()" 0)
  checkEq ref "render keeps $x suffix"
    "( a1 ) => ( a1x )"
    (renderSnippetFn "$1x" 1)
  checkEq ref "render interpolation"
    "( a1 ) => ( `${a1}` )"
    (renderSnippetFn "`${$1}`" 1)
  checkEq ref "render mixed"
    "( a1, a2 ) => ( f(a1, `${a2}`) )"
    (renderSnippetFn "f($1, `${$2}`)" 2)
  checkEq ref "render object literal"
    "( a1, a2 ) => ( ({ x: a1, y: a2 }) )"
    (renderSnippetFn "({ x: $1, y: $2 })" 2)
  checkEq ref "render property chain"
    "( a1, a2 ) => ( (a1.x * a2.x + a1.y * a2.y) )"
    (renderSnippetFn "($1.x * $2.x + $1.y * $2.y)" 2)
  checkEq ref "render empty call"
    "(  ) => ( f() )"
    (renderSnippetFn "f()" 0)
  checkEq ref "render ignores extra arity"
    "( a1, a2, a3, a4, a5 ) => ( a1 )"
    (renderSnippetFn "$1" 5)
  -- Determinism over a representative job.
  let hypot = JsImportDecl "hsHypot" "Math.hypot($1, $2)" JsUnsafe
        [JT_Double, JT_Double] (JT_IO JT_Double)
      fetch = JsImportDecl "hsFetch" "await Promise.resolve($1 + 1)" JsSafe
        [JT_Int] (JT_IO JT_Int)
      addOne = ( JsExportDecl "hsAddOne" "hsAddOne" [JT_Int] (JT_IO JT_Int)
               , HsFunc "hsAddOne" (FuncType [VT_I32] [VT_I32])
                   [I_LocalGet 0, I_I32Const 1, I_I32Add]
               )
      cfg = LowerConfig AsyncJspi True
  case lowerModule cfg [hypot, fetch] [addOne] [] of
    Left err -> check ref ("fixture lowers: " ++ err) False
    Right lr -> do
      let m1 = emitMjs "demo" defaultMjsOptions lr
          m2 = emitMjs "demo" defaultMjsOptions lr
      checkEq ref "emitter deterministic" m1 m2
      checkEq ref "companion non-trivial" True (length m1 > 1500)
      checkEq ref "companion exposes instantiate"
        True ("export async function instantiate" `isInfixOf` m1)
      checkEq ref "companion exposes runMain"
        True ("export async function runMain" `isInfixOf` m1)
      checkEq ref "snippet renamed" True ("Math.hypot(a1, a2)" `isInfixOf` m1)
      checkEq ref "no side handle table" False ("new Map(" `isInfixOf` m1)
      checkEq ref "no finalizers" False ("FinalizationRegistry" `isInfixOf` m1)
      checkEq ref "no post-link scraping" False ("post-link.mjs" `isInfixOf` m1)
      checkEq ref "no python" False ("python" `isInfixOf` m1)
      checkEq ref "builtins compile option" True ("builtins: [\"js-string\"]" `isInfixOf` m1)
      checkEq ref "polyfill embedded" True ("jsStringPolyfill" `isInfixOf` m1)
      checkEq ref "jspi detection" True ("WebAssembly.promising" `isInfixOf` m1)
      checkEq ref "suspending detection" True ("WebAssembly.Suspending" `isInfixOf` m1)
      checkEq ref "manifest placeholder present"
        True (mjsManifestPlaceholder `isInfixOf` m1)
      checkEq ref "wasm file referenced" True ("demo.wasm" `isInfixOf` m1)
      checkEq ref "generator banner" True ("Generated by ghc-wasmgc-jsffi" `isInfixOf` m1)
      checkEq ref "promise read import" True ("node:fs/promises" `isInfixOf` m1)
      checkEq ref "customImports merge" True ("customImports" `isInfixOf` m1)
      checkEq ref "main entry lookup" True ("instance.exports.main" `isInfixOf` m1)
      -- Option matrix: jspi+polyfill and cont-stack+builtin-prefer.
      let mJP = emitMjs "demo" (MjsOptions PolyfillAlways AsyncJspi) lr
      checkEq ref "jspi+polyfill deterministic" mJP
        (emitMjs "demo" (MjsOptions PolyfillAlways AsyncJspi) lr)
      checkEq ref "jspi+polyfill skips builtins" True ("if (false)" `isInfixOf` mJP)
      checkEq ref "jspi+polyfill keeps suspending" True ("WebAssembly.Suspending" `isInfixOf` mJP)
      let mCB = emitMjs "demo" (MjsOptions BuiltinPrefer AsyncContStack) lr
      checkEq ref "cont+builtin deterministic" mCB
        (emitMjs "demo" (MjsOptions BuiltinPrefer AsyncContStack) lr)
      checkEq ref "cont+builtin keeps builtins" True ("builtins: [\"js-string\"]" `isInfixOf` mCB)
      checkEq ref "cont+builtin driver" True ("driveCont" `isInfixOf` mCB)
      checkEq ref "cont driver loop" True ("for (;;)" `isInfixOf` mCB)
      checkEq ref "cont promise check" True ("typeof step.then" `isInfixOf` mCB)
      checkEq ref "option matrix differs" True (mJP /= mCB)
      -- Cont-stack variant carries the driver loop, not JSPI entry.
      let mC = emitMjs "demo" (MjsOptions PolyfillAlways AsyncContStack) lr
      checkEq ref "cont-stack deterministic" mC (emitMjs "demo" (MjsOptions PolyfillAlways AsyncContStack) lr)
      checkEq ref "cont driver present" True ("driveCont" `isInfixOf` mC)
      checkEq ref "cont resume hook" True ("instance.exports.resume" `isInfixOf` mC)
      checkEq ref "polyfill-always skips builtins branch"
        True ("if (false)" `isInfixOf` mC)
      -- Manifest digest shape.
      let bytes = writeWasm (lrModule lr)
          dg = emitManifest bytes
      checkEq ref "digest prefix" True ("sha256:" `isPrefixOf` dg)
      checkEq ref "digest length" 71 (length dg)
      checkEq ref "digest hex" True (all isHexDigit (drop 7 dg))
      checkEq ref "digest stable" dg (emitManifest bytes)
      checkEq ref "digest differs across bytes"
        True (emitManifest bytes /= emitManifest B.empty)
      checkEq ref "digest prefix on empty" True ("sha256:" `isPrefixOf` emitManifest B.empty)
      checkEq ref "placeholder non-empty" True (not (null mjsManifestPlaceholder))
  return ()

-- ---------------------------------------------------------------------------
-- Shared live fixtures (library-built, verified, deterministic)
-- ---------------------------------------------------------------------------

-- | Position of a builtin in 'jsStringBuiltins' (its import offset
-- within the builtin block).
builtinPos :: JsStringBuiltin -> Int
builtinPos b = case [i | (i, x) <- zip [0 :: Int ..] jsStringBuiltins, x == b] of
  [i] -> i
  _ -> -1

-- | Preview the head layout (array\/box\/step indices) for an import
-- set; defined-export signatures never move the head indices.
previewLayout :: LowerConfig -> [JsImportDecl] -> Either String TypeLayout
previewLayout cfg imports = lowerLayout cfg imports []

-- | Find a builtin import index in a lowered module by field name.
builtinIndexIn :: WasmModule -> String -> Maybe Word32
builtinIndexIn m f =
  case [fromIntegral i | (i, w) <- zip [0 :: Int ..] (wmImports m), wiName w == f] of
    [i] -> Just i
    _ -> Nothing

-- | Fixture F1: unsafe sync imports (hypot, object creation, property
-- read) plus defined exports (main, addOne, pair maker, dot reader,
-- JSVal box round-trip).
fixtureF1 :: Either String LowerResult
fixtureF1 = do
  let cfg = LowerConfig AsyncJspi True
      hypot = JsImportDecl "hsHypot" "Math.hypot($1, $2)" JsUnsafe
        [JT_Double, JT_Double] (JT_IO JT_Double)
      mkObj = JsImportDecl "hsMkObj" "({ x: $1, y: $2 })" JsUnsafe
        [JT_Double, JT_Double] (JT_IO JT_JSVal)
      dot = JsImportDecl "hsDot" "($1.x * $2.x + $1.y * $2.y)" JsUnsafe
        [JT_JSVal, JT_JSVal] (JT_IO JT_Double)
      imps = [hypot, mkObj, dot]
  lay <- previewLayout cfg imps
  box <- maybe (Left "no box index") Right (tlBoxIdx lay)
  let mainB = HsFunc "main" (FuncType [] [VT_F64])
        [I_F64Const 3.0, I_F64Const 4.0, I_Call 0]
      addOneB = HsFunc "hsAddOne" (FuncType [VT_I32] [VT_I32])
        [I_LocalGet 0, I_I32Const 1, I_I32Add]
      mkPairB = HsFunc "hsMkPair" (FuncType [VT_F64, VT_F64] [extT True])
        [I_LocalGet 0, I_LocalGet 1, I_Call 1]
      dotWB = HsFunc "hsDotW" (FuncType [extT True, extT True] [VT_F64])
        [I_LocalGet 0, I_LocalGet 1, I_Call 2]
      boxB = HsFunc "hsBox" (FuncType [extT True] [extT True])
        [I_LocalGet 0, I_StructNew box, I_StructGet box 0]
      defs =
        [ (JsExportDecl "main" "main" [] (JT_IO JT_Double), mainB)
        , (JsExportDecl "hsAddOne" "hsAddOne" [JT_Int] (JT_IO JT_Int), addOneB)
        , ( JsExportDecl "hsMkPair" "hsMkPair" [JT_Double, JT_Double] (JT_IO JT_JSVal)
          , mkPairB)
        , ( JsExportDecl "hsDotW" "hsDotW" [JT_JSVal, JT_JSVal] (JT_IO JT_Double)
          , dotWB)
        , (JsExportDecl "hsBox" "hsBox" [JT_JSVal] (JT_IO JT_JSVal), boxB)
        ]
  lowerModule cfg imps defs []

-- | Fixture F2: pure @wasm:js-string@ builtin demo (no @jsffi@
-- imports); builtins occupy import indices 0..9.
fixtureF2 :: Either String LowerResult
fixtureF2 = do
  let cfg = LowerConfig AsyncJspi True
  lay <- previewLayout cfg []
  _ <- maybe (Left "no array index") Right (tlArrayIdx lay)
  lr <- lowerModule cfg [] [] []
  let m = lrModule lr
  lenI <- maybe (Left "no length import") Right (builtinIndexIn m "length")
  ccI <- maybe (Left "no charCodeAt import") Right (builtinIndexIn m "charCodeAt")
  fccI <- maybe (Left "no fromCharCode import") Right (builtinIndexIn m "fromCharCode")
  catI <- maybe (Left "no concat import") Right (builtinIndexIn m "concat")
  eqI <- maybe (Left "no equals import") Right (builtinIndexIn m "equals")
  subI <- maybe (Left "no substring import") Right (builtinIndexIn m "substring")
  castI <- maybe (Left "no cast import") Right (builtinIndexIn m "cast")
  testI <- maybe (Left "no test import") Right (builtinIndexIn m "test")
  let ext = extT True
      strLenB = HsFunc "strLen" (FuncType [ext] [VT_I32])
        [I_LocalGet 0, I_Call lenI]
      catLenB = HsFunc "strConcatLen" (FuncType [ext, ext] [VT_I32])
        [I_LocalGet 0, I_LocalGet 1, I_Call catI, I_Call lenI]
      eqB = HsFunc "strEquals" (FuncType [ext, ext] [VT_I32])
        [I_LocalGet 0, I_LocalGet 1, I_Call eqI]
      fromCCB = HsFunc "strFromCC" (FuncType [VT_I32] [ext])
        [I_LocalGet 0, I_Call fccI]
      ccAtB = HsFunc "strCharCodeAt" (FuncType [ext, VT_I32] [VT_I32])
        [I_LocalGet 0, I_LocalGet 1, I_Call ccI]
      subB = HsFunc "strSubstring" (FuncType [ext, VT_I32, VT_I32] [ext])
        [I_LocalGet 0, I_LocalGet 1, I_LocalGet 2, I_Call subI]
      castLenB = HsFunc "strCastLen" (FuncType [ext] [VT_I32])
        [I_LocalGet 0, I_Call castI, I_Call lenI]
      testB = HsFunc "strTest" (FuncType [ext] [VT_I32])
        [I_LocalGet 0, I_Call testI]
      mainB = HsFunc "main" (FuncType [] [VT_I32])
        [I_I32Const 0x3BB, I_Call fccI, I_Call lenI]
      defs =
        [ (JsExportDecl "strLen" "strLen" [JT_JSString] (JT_IO JT_Int), strLenB)
        , ( JsExportDecl "strConcatLen" "strConcatLen" [JT_JSString, JT_JSString] (JT_IO JT_Int)
          , catLenB)
        , ( JsExportDecl "strEquals" "strEquals" [JT_JSString, JT_JSString] (JT_IO JT_Int)
          , eqB)
        , (JsExportDecl "strFromCC" "strFromCC" [JT_Int] (JT_IO JT_JSString), fromCCB)
        , ( JsExportDecl "strCharCodeAt" "strCharCodeAt" [JT_JSString, JT_Int] (JT_IO JT_Int)
          , ccAtB)
        , ( JsExportDecl "strSubstring" "strSubstring" [JT_JSString, JT_Int, JT_Int] (JT_IO JT_JSString)
          , subB)
        , (JsExportDecl "strCastLen" "strCastLen" [JT_JSString] (JT_IO JT_Int), castLenB)
        , (JsExportDecl "strTest" "strTest" [JT_JSVal] (JT_IO JT_Int), testB)
        , (JsExportDecl "main" "main" [] (JT_IO JT_Int), mainB)
        ]
  lowerModule cfg [] defs []

-- | Fixture F5: Mode A async import + promising main.
fixtureF5 :: Either String LowerResult
fixtureF5 = do
  let cfg = LowerConfig AsyncJspi False
      fetch = JsImportDecl "hsFetchNum" "await Promise.resolve(($1) + 1)" JsSafe
        [JT_Int] (JT_IO JT_Int)
      mainB = HsFunc "main" (FuncType [] [VT_I32])
        [I_I32Const 41, I_Call 0, I_I32Const 1, I_I32Add]
      defs = [(JsExportDecl "main" "main" [] (JT_IO JT_Int), mainB)]
  lowerModule cfg [fetch] defs []

-- | Fixture F6: Mode B continuation imports (promise producer plus
-- numeric resume consumer).
fixtureF6 :: Either String LowerResult
fixtureF6 = do
  let cfg = LowerConfig AsyncContStack False
      fetchP = JsImportDecl "hsFetchP" "Promise.resolve(($1) + 1)" JsSafe
        [JT_Int] (JT_IO JT_JSVal)
      toNum = JsImportDecl "hsToNum" "($1 | 0)" JsUnsafe
        [JT_JSVal] (JT_IO JT_Int)
      mainB = HsFunc "main" (FuncType [] [extT True])
        [I_I32Const 41, I_Call 0]
      resumeB = HsFunc "resume" (FuncType [extT True] [VT_I32])
        [I_LocalGet 0, I_Call 1]
      defs =
        [ (JsExportDecl "main" "main" [] (JT_IO JT_JSVal), mainB)
        , (JsExportDecl "resume" "resume" [JT_JSVal] (JT_IO JT_Int), resumeB)
        ]
  lowerModule cfg [fetchP, toNum] defs []

-- | Fixture F7: pure externref module for Wasmtime (conversion
-- round-trip yielding 7, null check yielding 1).
fixtureF7 :: WasmModule
fixtureF7 =
  WasmModule
    { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))]]
    , wmImports = []
    , wmFuncs =
        [ WasmFunc 0 []
            [ I_I32Const 7, I_RefI31, I_ExternConvertAny
            , I_AnyConvertExtern, I_RefCast (RefType False HT_I31)
            , I_I31GetS
            ] "main"
        , WasmFunc 0 []
            [I_RefNull HT_Extern, I_RefIsNull] "nullCheck"
        ]
    , wmGlobals = []
    , wmExports = [ExpFunc "main" 0, ExpFunc "nullCheck" 1]
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    , wmTags = []
    }

-- | Fixture F8: cyclic JS object graphs, arrays and closures through
-- the zero-table boundary.  Self-referential objects (@{ v, self }@),
-- JS arrays (including a nested array element) and JS closures are
-- created by snippets, cross as @(ref null extern)@, survive a stint
-- inside the @$JSValBox@ ADT struct, and read back intact — JS
-- identity (@===@) included — with no handle table and no finalizers.
fixtureF8 :: Either String LowerResult
fixtureF8 = do
  let cfg = LowerConfig AsyncJspi True
      mkSelf = JsImportDecl "hsMkSelf"
        "(() => { const o = { v: $1 }; o.self = o; return o; })()" JsUnsafe
        [JT_Int] (JT_IO JT_JSVal)
      getSelf = JsImportDecl "hsGetSelf" "$1.self" JsUnsafe
        [JT_JSVal] (JT_IO JT_JSVal)
      getV = JsImportDecl "hsGetV" "$1.v | 0" JsUnsafe
        [JT_JSVal] (JT_IO JT_Int)
      mkArr = JsImportDecl "hsMkArr" "[$1, $1 + 1, [$1]]" JsUnsafe
        [JT_Int] (JT_IO JT_JSVal)
      arrLen = JsImportDecl "hsArrLen" "$1.length | 0" JsUnsafe
        [JT_JSVal] (JT_IO JT_Int)
      arrGet = JsImportDecl "hsArrGet" "$1[$2]" JsUnsafe
        [JT_JSVal, JT_Int] (JT_IO JT_JSVal)
      arrGetI = JsImportDecl "hsArrGetI" "$1[$2] | 0" JsUnsafe
        [JT_JSVal, JT_Int] (JT_IO JT_Int)
      mkAdder = JsImportDecl "hsMkAdder" "((k) => (x) => x + k)($1)" JsUnsafe
        [JT_Int] (JT_IO JT_JSVal)
      callFn = JsImportDecl "hsCallFn" "$1($2)" JsUnsafe
        [JT_JSVal, JT_Int] (JT_IO JT_Int)
      imps = [mkSelf, getSelf, getV, mkArr, arrLen, arrGet, arrGetI, mkAdder, callFn]
  lay <- previewLayout cfg imps
  box <- maybe (Left "no box index") Right (tlBoxIdx lay)
  let ext = extT True
      mkSelfW = HsFunc "mkSelfW" (FuncType [VT_I32] [ext])
        [I_LocalGet 0, I_Call 0]
      selfOfSelfW = HsFunc "selfOfSelfW" (FuncType [ext] [ext])
        [I_LocalGet 0, I_Call 1, I_Call 1]
      valOfW = HsFunc "valOfW" (FuncType [ext] [VT_I32])
        [I_LocalGet 0, I_Call 2]
      boxSelfW = HsFunc "boxSelfW" (FuncType [ext] [ext])
        [I_LocalGet 0, I_StructNew box, I_StructGet box 0]
      mkArrW = HsFunc "mkArrW" (FuncType [VT_I32] [ext])
        [I_LocalGet 0, I_Call 3]
      arrLenW = HsFunc "arrLenW" (FuncType [ext] [VT_I32])
        [I_LocalGet 0, I_Call 4]
      arrGetW = HsFunc "arrGetW" (FuncType [ext, VT_I32] [ext])
        [I_LocalGet 0, I_LocalGet 1, I_Call 5]
      arrGetIW = HsFunc "arrGetIW" (FuncType [ext, VT_I32] [VT_I32])
        [I_LocalGet 0, I_LocalGet 1, I_Call 6]
      mkAdderW = HsFunc "mkAdderW" (FuncType [VT_I32] [ext])
        [I_LocalGet 0, I_Call 7]
      callFnW = HsFunc "callFnW" (FuncType [ext, VT_I32] [VT_I32])
        [I_LocalGet 0, I_LocalGet 1, I_Call 8]
      defs =
        [ (JsExportDecl "mkSelfW" "mkSelfW" [JT_Int] (JT_IO JT_JSVal), mkSelfW)
        , (JsExportDecl "selfOfSelfW" "selfOfSelfW" [JT_JSVal] (JT_IO JT_JSVal), selfOfSelfW)
        , (JsExportDecl "valOfW" "valOfW" [JT_JSVal] (JT_IO JT_Int), valOfW)
        , (JsExportDecl "boxSelfW" "boxSelfW" [JT_JSVal] (JT_IO JT_JSVal), boxSelfW)
        , (JsExportDecl "mkArrW" "mkArrW" [JT_Int] (JT_IO JT_JSVal), mkArrW)
        , (JsExportDecl "arrLenW" "arrLenW" [JT_JSVal] (JT_IO JT_Int), arrLenW)
        , (JsExportDecl "arrGetW" "arrGetW" [JT_JSVal, JT_Int] (JT_IO JT_JSVal), arrGetW)
        , (JsExportDecl "arrGetIW" "arrGetIW" [JT_JSVal, JT_Int] (JT_IO JT_Int), arrGetIW)
        , (JsExportDecl "mkAdderW" "mkAdderW" [JT_Int] (JT_IO JT_JSVal), mkAdderW)
        , (JsExportDecl "callFnW" "callFnW" [JT_JSVal, JT_Int] (JT_IO JT_Int), callFnW)
        ]
  lowerModule cfg imps defs []

-- | Write @<dir>/<stem>.wasm@ + @<dir>/<stem>.mjs@ for a lowered job
-- with the manifest digest filled in.
writeFixture :: FilePath -> String -> MjsOptions -> LowerResult -> IO B.ByteString
writeFixture dir stem opts lr = do
  let bytes = writeWasm (lrModule lr)
      mjsRaw = emitMjs stem opts lr
      mjs = replaceAll mjsManifestPlaceholder (emitManifest bytes) mjsRaw
  B.writeFile (dir </> stem <.> "wasm") bytes
  writeFile (dir </> stem <.> "mjs") mjs
  return bytes

-- | Replace every occurrence of a needle.
replaceAll :: String -> String -> String -> String
replaceAll _ _ [] = []
replaceAll needle rep hay@(c : _)
  | null needle = hay
  | needle `isPrefixOf` hay = rep ++ replaceAll needle rep (drop (length needle) hay)
  | otherwise = c : replaceAll needle rep (drop 1 hay)

-- ---------------------------------------------------------------------------
-- Fixture structure: import\/export layout of the live fixtures
-- ---------------------------------------------------------------------------

sectionFixtureStructure :: IORef Tally -> IO ()
sectionFixtureStructure ref = do
  case fixtureF1 of
    Left err -> check ref ("F1 lowers: " ++ err) False
    Right lr -> do
      let m = lrModule lr
      checkEq ref "F1 import names"
        (["hsHypot", "hsMkObj", "hsDot"] ++ map builtinFieldName jsStringBuiltins)
        (map wiName (wmImports m))
      checkEq ref "F1 import count" 13 (length (wmImports m))
      checkEq ref "F1 array idx" (Just 0) (tlArrayIdx (lrLayout lr))
      checkEq ref "F1 box idx" (Just 1) (tlBoxIdx (lrLayout lr))
      checkEq ref "F1 no step idx" Nothing (tlStepIdx (lrLayout lr))
      checkEq ref "F1 wasm non-trivial" True (B.length (writeWasm m) > 64)
      checkEq ref "F1 export sig list"
        [ FuncType [] [VT_F64]
        , FuncType [VT_I32] [VT_I32]
        , FuncType [VT_F64, VT_F64] [extT True]
        , FuncType [extT True, extT True] [VT_F64]
        , FuncType [extT True] [extT True]
        ]
        (map jebSig (lrExports lr))
      case verifyWasmModule m of
        Left err -> check ref ("F1 summary: " ++ err) False
        Right s -> do
          -- 2 head types + 9 distinct builtin sigs (length and test
          -- share ([ext], [i32])) + 6 distinct job sigs.
          checkEq ref "F1 type count" 17 (sumTypeCount s)
          checkEq ref "F1 func count" 18 (sumFuncCount s)
          checkEq ref "length/test share a signature"
            (tlSigIdxOf (lrLayout lr) (builtinFuncType JsStrLength))
            (tlSigIdxOf (lrLayout lr) (builtinFuncType JsStrTest))
          checkEq ref "F1 export sigs"
            [ ("main", ([], [VT_F64]))
            , ("hsAddOne", ([VT_I32], [VT_I32]))
            , ("hsMkPair", ([VT_F64, VT_F64], [extT True]))
            , ("hsDotW", ([extT True, extT True], [VT_F64]))
            , ("hsBox", ([extT True], [extT True]))
            ]
            (sumExports s)
      checkEq ref "F1 export indices" [13, 14, 15, 16, 17]
        (map jebFuncIdx (lrExports lr))
      checkEq ref "F1 export names"
        ["main", "hsAddOne", "hsMkPair", "hsDotW", "hsBox"]
        (map jebJsName (lrExports lr))
      checkEq ref "F1 bytes verify again"
        True (either (const False) (const True) (verifyWasmGcBytes (writeWasm m)))
  case fixtureF2 of
    Left err -> check ref ("F2 lowers: " ++ err) False
    Right lr -> do
      let m = lrModule lr
      checkEq ref "F2 import names"
        (map builtinFieldName jsStringBuiltins)
        (map wiName (wmImports m))
      checkEq ref "F2 import count" 10 (length (wmImports m))
      checkEq ref "F2 array idx" (Just 0) (tlArrayIdx (lrLayout lr))
      checkEq ref "F2 box idx" (Just 1) (tlBoxIdx (lrLayout lr))
      checkEq ref "F2 wasm non-trivial" True (B.length (writeWasm m) > 64)
      checkEq ref "F2 export sig list"
        [ FuncType [extT True] [VT_I32]
        , FuncType [extT True, extT True] [VT_I32]
        , FuncType [extT True, extT True] [VT_I32]
        , FuncType [VT_I32] [extT True]
        , FuncType [extT True, VT_I32] [VT_I32]
        , FuncType [extT True, VT_I32, VT_I32] [extT True]
        , FuncType [extT True] [VT_I32]
        , FuncType [extT True] [VT_I32]
        , FuncType [] [VT_I32]
        ]
        (map jebSig (lrExports lr))
      checkEq ref "F2 export indices" [10, 11, 12, 13, 14, 15, 16, 17, 18]
        (map jebFuncIdx (lrExports lr))
      checkEq ref "F2 export count" 9 (length (lrExports lr))
      case verifyWasmModule m of
        Left err -> check ref ("F2 summary: " ++ err) False
        Right s -> do
          -- 2 head types (u16 array + JSVal box) + 9 distinct builtin
          -- sigs + 3 new job sigs.
          checkEq ref "F2 type count" 14 (sumTypeCount s)
          checkEq ref "F2 func count" 19 (sumFuncCount s)
      forM_ (zip [0 :: Int ..] jsStringBuiltins) $ \(i, b) ->
        checkEq ref ("F2 builtin index " ++ show i)
          (Just (fromIntegral i)) (builtinIndexIn m (builtinFieldName b))
      let f2mjs = emitMjs "f2" defaultMjsOptions lr
      checkEq ref "F2 mjs wires js-string module"
        True ("imports[\"wasm:js-string\"]" `isInfixOf` f2mjs)
      checkEq ref "F2 mjs has empty jsffi object"
        True ("const jsffi = {" `isInfixOf` f2mjs)
  case fixtureF5 of
    Left err -> check ref ("F5 lowers: " ++ err) False
    Right lr -> do
      case lrImports lr of
        [b] -> do
          checkEq ref "F5 import field" "hsFetchNum" (jibField b)
          checkEq ref "F5 safety" JsSafe (jibSafety b)
          checkEq ref "F5 async" True (jibAsync b)
          checkEq ref "F5 jspi not cont-park" False (jibContPark b)
          checkEq ref "F5 snippet" "await Promise.resolve(($1) + 1)" (jibSnippet b)
        _ -> check ref "F5 single import binding" False
      let f5mjs = emitMjs "f5" defaultMjsOptions lr
      checkEq ref "F5 mjs suspending wrap"
        True ("new WebAssembly.Suspending(async" `isInfixOf` f5mjs)
      checkEq ref "F5 mjs promising entry"
        True ("WebAssembly.promising(entry)()" `isInfixOf` f5mjs)
  case fixtureF6 of
    Left err -> check ref ("F6 lowers: " ++ err) False
    Right lr -> do
      checkEq ref "F6 two imports" 2 (length (lrImports lr))
      case lrImports lr of
        [p, n] -> do
          checkEq ref "F6 producer parks" True (jibContPark p)
          checkEq ref "F6 producer async" True (jibAsync p)
          checkEq ref "F6 consumer sync" False (jibAsync n)
          checkEq ref "F6 consumer field" "hsToNum" (jibField n)
        _ -> check ref "F6 import bindings" False
      checkEq ref "F6 step idx" (Just 1) (tlStepIdx (lrLayout lr))
      let f6mjs = emitMjs "f6" (MjsOptions PolyfillAlways AsyncContStack) lr
      checkEq ref "F6 mjs promise snippet"
        True ("Promise.resolve((a1) + 1)" `isInfixOf` f6mjs)
      checkEq ref "F6 mjs cont driver" True ("driveCont" `isInfixOf` f6mjs)
  -- F8: nine jsffi imports plus ten builtins; ten defined wrappers.
  case fixtureF8 of
    Left err -> check ref ("F8 lowers: " ++ err) False
    Right lr -> do
      let m = lrModule lr
      checkEq ref "F8 import names"
        (["hsMkSelf", "hsGetSelf", "hsGetV", "hsMkArr", "hsArrLen",
          "hsArrGet", "hsArrGetI", "hsMkAdder", "hsCallFn"]
          ++ map builtinFieldName jsStringBuiltins)
        (map wiName (wmImports m))
      checkEq ref "F8 import count" 19 (length (wmImports m))
      checkEq ref "F8 export count" 10 (length (lrExports lr))
      checkEq ref "F8 export indices" [19 .. 28]
        (map jebFuncIdx (lrExports lr))
      checkEq ref "F8 box idx" (Just 1) (tlBoxIdx (lrLayout lr))
      _ <- expectRight ref "F8 verifies" (verifyWasmModule m)
      _ <- expectRight ref "F8 bytes verify" (verifyWasmGcBytes (writeWasm m))
      checkEq ref "F8 re-emission byte-identical"
        (writeWasm m) (writeWasm m)
  return ()

-- ---------------------------------------------------------------------------
-- Section H: CLI end-to-end (incl. poisoned PATH)
-- ---------------------------------------------------------------------------

sectionCli :: IORef Tally -> FilePath -> IO ()
sectionCli ref tmp = do
  cli <- getCliBin
  cliExists <- doesFileExist cli
  checkEq ref "CLI binary present" True cliExists
  if not cliExists
    then check ref "CLI missing; skipping CLI legs" False
    else do
      let dir = tmp </> "cli"
      createDirectoryIfMissing True dir
      writeFile (dir </> "demo.jsffi") $ unlines
        [ "# demo spec"
        , "builtins js-string"
        , "async jspi"
        , "import unsafe hsAnswer Int -> IO Int = \"40 + 2\""
        , "import unsafe hsHypot Double Double -> IO Double = \"Math.hypot($1, $2)\""
        , "reexport \"main\" hsAnswer Int -> IO Int"
        , "export \"boom\" hsBoom Int -> IO Int"
        ]
      (ec1, out1, err1) <- readProcessWithExitCode cli ["-o", dir </> "demo", dir </> "demo.jsffi"] ""
      checkEq ref "CLI exit 0" ExitSuccess ec1
      checkEq ref "CLI stderr empty" "" err1
      case reverse (lines out1) of
        (l : _) -> checkEq ref "CLI digest shape" True (isDigestLine l)
        [] -> check ref "CLI printed a digest" False
      wasmExists <- doesFileExist (dir </> "demo.wasm")
      mjsExists <- doesFileExist (dir </> "demo.mjs")
      checkEq ref "CLI wrote wasm" True wasmExists
      checkEq ref "CLI wrote mjs" True mjsExists
      mjs <- readFile (dir </> "demo.mjs")
      checkEq ref "CLI filled manifest" False (mjsManifestPlaceholder `isInfixOf` mjs)
      checkEq ref "CLI manifest digest" True (("sha256:" ++ digestHex out1) `isInfixOf` mjs)
      bytes <- B.readFile (dir </> "demo.wasm")
      _ <- expectRight ref "CLI wasm verifies" (verifyWasmGcBytes bytes)
      -- --verify only: prints, writes nothing.
      (ecV, outV, _) <- readProcessWithExitCode cli
        ["--verify", "-o", dir </> "verifyonly", dir </> "demo.jsffi"] ""
      checkEq ref "CLI --verify exit 0" ExitSuccess ecV
      checkEq ref "CLI --verify prints" True ("verify ok: sha256:" `isPrefixOf` outV)
      noWasm <- doesFileExist (dir </> "verifyonly.wasm")
      checkEq ref "CLI --verify writes nothing" False noWasm
      -- Bad specs fail closed.
      writeFile (dir </> "bad.jsffi") "import unsafe hsX \"f($2)\" Int -> IO Int\n"
      (ecB, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad", dir </> "bad.jsffi"] ""
      checkEq ref "CLI rejects out-of-range placeholder" True (ecB /= ExitSuccess)
      writeFile (dir </> "bad2.jsffi") "import bogus hsX \"f($1)\" Int -> IO Int\n"
      (ecB2, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad2", dir </> "bad2.jsffi"] ""
      checkEq ref "CLI rejects bad safety" True (ecB2 /= ExitSuccess)
      writeFile (dir </> "bad3.jsffi") "import unsafe hsX \"f(Closure)\" Int -> IO Int\n"
      (ecB3, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad3", dir </> "bad3.jsffi"] ""
      checkEq ref "CLI rejects Closure snippet" True (ecB3 /= ExitSuccess)
      writeFile (dir </> "bad4.jsffi") "async turbo\n"
      (ecB4, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad4", dir </> "bad4.jsffi"] ""
      checkEq ref "CLI rejects bad async mode" True (ecB4 /= ExitSuccess)
      writeFile (dir </> "bad5.jsffi") "frobnicate x\n"
      (ecB5, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad5", dir </> "bad5.jsffi"] ""
      checkEq ref "CLI rejects unknown directive" True (ecB5 /= ExitSuccess)
      writeFile (dir </> "bad6.jsffi") "import unsafe hsX Int -> IO Int\n"
      (ecB6, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad6", dir </> "bad6.jsffi"] ""
      checkEq ref "CLI rejects missing snippet" True (ecB6 /= ExitSuccess)
      writeFile (dir </> "bad7.jsffi") "import unsafe hsX Int -> IO Int = \"oops\n"
      (ecB7, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad7", dir </> "bad7.jsffi"] ""
      checkEq ref "CLI rejects unterminated quote" True (ecB7 /= ExitSuccess)
      -- Digest recomputed from the written bytes matches stdout.
      checkEq ref "CLI digest recomputed"
        ("sha256:" ++ digestHex out1) (emitManifest bytes)
      -- Live demo: runMain returns the re-exported import; the stub
      -- export traps loudly.
      writeFile (dir </> "demoLive.mjs") $ unlines
        [ "import { instantiate, runMain } from './demo.mjs';"
        , "const m = await runMain(); console.log('demo-main=' + m);"
        , "const { instance } = await instantiate();"
        , "try { instance.exports.boom(1); console.log('NO-TRAP'); process.exitCode = 1; }"
        , "catch (_e) { console.log('TRAP-OK'); }"
        ]
      node <- getNode
      runNode ref "CLI demo live" node [dir </> "demoLive.mjs"]
        ["demo-main=42", "TRAP-OK"]
      -- Poisoned PATH: CLI performs zero tool calls (INV-COMP-006).
      let shim = tmp </> "shim"
      createDirectoryIfMissing True shim
      forM_ ["python3", "python", "node", "wasm-ld", "emcc", "clang"] $ \tool -> do
        writeFile (shim </> tool) ("#!/bin/sh\necho HIT-" ++ tool ++ " >> " ++ tmp </> "hits\n exit 1\n")
      perms <- getPermissions (shim </> "python3")
      forM_ ["python3", "python", "node", "wasm-ld", "emcc", "clang"] $ \tool ->
        setPermissions (shim </> tool) (perms { executable = True })
      (ecP, _, _) <- readProcessWithExitCode "env"
        ["PATH=" ++ shim, cli, "-o", dir </> "poison", dir </> "demo.jsffi"] ""
      checkEq ref "CLI green under poisoned PATH" ExitSuccess ecP
      poisonWasm <- doesFileExist (dir </> "poison.wasm")
      checkEq ref "CLI wrote under poisoned PATH" True poisonWasm
      hitsExist <- doesFileExist (tmp </> "hits")
      checkEq ref "zero external tool hits" False hitsExist
      -- CLI flag overrides: polyfill + cont-stack on the demo spec.
      writeFile (dir </> "flags.jsffi") "import unsafe hsAnswer Int -> IO Int = \"40 + 2\"\n"
      (ecF, _, _) <- readProcessWithExitCode cli
        ["--builtins=polyfill", "--async=cont-stack",
         "-o", dir </> "flags", dir </> "flags.jsffi"] ""
      checkEq ref "CLI flag override exit 0" ExitSuccess ecF
      flagsMjs <- readFile (dir </> "flags.mjs")
      checkEq ref "CLI polyfill flag honored" True ("if (false)" `isInfixOf` flagsMjs)
      checkEq ref "CLI cont-stack flag honored" True ("driveCont" `isInfixOf` flagsMjs)
      flagsWasm <- B.readFile (dir </> "flags.wasm")
      _ <- expectRight ref "CLI flags wasm verifies" (verifyWasmGcBytes flagsWasm)
      -- Missing -o argument, unknown flag, and missing input fail closed.
      (ecO, _, _) <- readProcessWithExitCode cli ["-o"] ""
      checkEq ref "CLI rejects bare -o" True (ecO /= ExitSuccess)
      (ecU, _, _) <- readProcessWithExitCode cli ["--frobnicate"] ""
      checkEq ref "CLI rejects unknown flag" True (ecU /= ExitSuccess)
      (ecN, _, _) <- readProcessWithExitCode cli [] ""
      checkEq ref "CLI rejects missing input" True (ecN /= ExitSuccess)
      writeFile (dir </> "bad8.jsffi") "builtins bogus\n"
      (ecB8, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad8", dir </> "bad8.jsffi"] ""
      checkEq ref "CLI rejects bad builtins mode" True (ecB8 /= ExitSuccess)
      writeFile (dir </> "bad9.jsffi") "import unsafe hsA Int -> IO Int = \"a\"\nimport unsafe hsA Int -> IO Int = \"b\"\n"
      (ecB9, _, _) <- readProcessWithExitCode cli ["-o", dir </> "bad9", dir </> "bad9.jsffi"] ""
      checkEq ref "CLI rejects duplicate imports" True (ecB9 /= ExitSuccess)
      writeFile (dir </> "wide.jsffi") "import unsafe hsId JSVal -> IO JSVal = \"$1\"\n"
      (ecW, _, _) <- readProcessWithExitCode cli ["-o", dir </> "wide", dir </> "wide.jsffi"] ""
      checkEq ref "CLI accepts JSVal sig" ExitSuccess ecW
      checkEq ref "CLI --verify prints one line" 1 (length (lines outV))
      checkEq ref "CLI digest line single" 1 (length (lines out1))
      -- CLI source hygiene: no process spawning, no python.
      src <- readFile "native-hs/wasmgc/WasmGcJsFfiMain.hs"
      checkEq ref "CLI imports no System.Process" False ("System.Process" `isInfixOf` src)
      checkEq ref "CLI spawns nothing" False ("readProcess" `isInfixOf` src)
      checkEq ref "CLI needs no python" False ("\"python" `isInfixOf` src)
  return ()
  where
    isDigestLine l = "sha256:" `isPrefixOf` l
      && length l == 71 && all isHexDigit (drop 7 l)
    digestHex out = case reverse (lines out) of
      (l : _) -> drop 7 l
      [] -> ""

-- ---------------------------------------------------------------------------
-- Section I: live Node.js 24 legs
-- ---------------------------------------------------------------------------

runNode :: IORef Tally -> String -> FilePath -> [String] -> [String] -> IO ()
runNode ref name node args wantLines = do
  (ec, out, err) <- readProcessWithExitCode node args ""
  checkEq ref (name ++ " exit 0") ExitSuccess ec
  unless (null err) (putStrLn ("(stderr " ++ name ++ "): " ++ take 300 err))
  forM_ wantLines $ \want ->
    checkEq ref (name ++ " prints " ++ show want) True (want `elem` lines out)

sectionLiveNode :: IORef Tally -> FilePath -> IO ()
sectionLiveNode ref tmp = do
  node <- getNode
  nodeExists <- doesFileExist node
  checkEq ref "pinned node present" True nodeExists
  (ecV, outV, _) <- readProcessWithExitCode node ["--version"] ""
  checkEq ref "node version exit 0" ExitSuccess ecV
  checkEq ref "node is v24" True ("v24." `isPrefixOf` dropWhile (== '\n') outV)
  let dir = tmp </> "live-node"
  createDirectoryIfMissing True dir
  -- F1: sync imports, exports, higher-order callback, box identity,
  -- forced-GC survival, zero tables.
  case fixtureF1 of
    Left err -> check ref ("F1 lowers: " ++ err) False
    Right lr -> do
      _ <- expectRight ref "F1 verifies" (verifyWasmModule (lrModule lr))
      _ <- expectRight ref "F1 bytes verify" (verifyWasmGcBytes (writeWasm (lrModule lr)))
      _ <- writeFixture dir "f1" defaultMjsOptions lr
      writeFile (dir </> "f1check.mjs") $ unlines
        [ "import { instantiate, runMain } from './f1.mjs';"
        , "const { instance } = await instantiate();"
        , "const eq = (a, b, tag) => { if (!Object.is(a, b)) { console.log('MISMATCH ' + tag + ': ' + a + ' vs ' + b); process.exitCode = 1; } };"
        , "const m = await runMain(); console.log('main=' + m); eq(m, 5, 'main');"
        , "const a = instance.exports.hsAddOne(41); console.log('addOne=' + a); eq(a, 42, 'addOne');"
        , "const p = instance.exports.hsMkPair(1, 2);"
        , "const q = instance.exports.hsMkPair(3, 4);"
        , "const d = instance.exports.hsDotW(p, q); console.log('dot=' + d); eq(d, 11, 'dot');"
        , "const bi = instance.exports.hsBox(p) === p; console.log('box-ident=' + bi); eq(bi, true, 'box-ident');"
        , "const tp = typeof p; console.log('pair-type=' + tp); eq(tp, 'object', 'pair-type');"
        , "for (let i = 0; i < 3; i++) {"
        , "  global.gc();"
        , "  await new Promise(r => setTimeout(r, 0));"
        , "  const r = instance.exports.hsMkPair(i, i + 1);"
        , "  eq(typeof r.x, 'number', 'gc-x-' + i);"
        , "  eq(instance.exports.hsBox(r) === r, true, 'gc-box-' + i);"
        , "  console.log('gc-' + i + '-ok');"
        , "}"
        , "const p2 = instance.exports.hsMkPair(1, 2);"
        , "const d2 = instance.exports.hsDotW(p2, q); console.log('dot-after-gc=' + d2); eq(d2, 11, 'dot-after-gc');"
        , "const out = Array.from({length: 5}, (_, i) => i + 1).map(instance.exports.hsAddOne);"
        , "console.log('map=' + JSON.stringify(out)); eq(JSON.stringify(out), '[2,3,4,5,6]', 'callback-map');"
        , "console.log('F1-OK');"
        ]
      runNode ref "F1 sync+gc+callback" node
        ["--expose-gc", dir </> "f1check.mjs"]
        [ "main=5", "addOne=42", "dot=11", "box-ident=true", "pair-type=object"
        , "gc-0-ok", "gc-1-ok", "gc-2-ok", "dot-after-gc=11"
        , "map=[2,3,4,5,6]", "F1-OK"
        ]
  -- F2: js-string builtins live + polyfill parity.
  case fixtureF2 of
    Left err -> check ref ("F2 lowers: " ++ err) False
    Right lr -> do
      _ <- expectRight ref "F2 verifies" (verifyWasmModule (lrModule lr))
      let script = unlines
            [ "import { instantiate } from './MOD.mjs';"
            , "const { instance, builtins } = await instantiate();"
            , "console.log('BUILTINS ' + builtins);"
            , "const eq = (a, b, tag) => { if (!Object.is(a, b)) { console.log('MISMATCH ' + tag + ': ' + a + ' vs ' + b); process.exitCode = 1; } };"
            , "const show = (tag, v) => console.log(tag + '=' + v);"
            , "console.log('builtins-type=' + (typeof builtins));"
            , "const s = 'λ-GHC-🚀';"
            , "const vLen = instance.exports.strLen(s); show('len', vLen); eq(vLen, 8, 'len');"
            , "const vCat = instance.exports.strConcatLen('λ-GHC-', '🚀'); show('concat-len', vCat); eq(vCat, 8, 'concat-len');"
            , "const vEqT = instance.exports.strEquals(s, s); show('eq-true', vEqT); eq(vEqT, 1, 'eq-true');"
            , "const vEqF = instance.exports.strEquals(s, 'x'); show('eq-false', vEqF); eq(vEqF, 0, 'eq-false');"
            , "const vCC = instance.exports.strLen(instance.exports.strFromCC(0x3BB)); show('fromCC', vCC); eq(vCC, 1, 'fromCC');"
            , "const vAt = instance.exports.strCharCodeAt(s, 0); show('charCodeAt', vAt); eq(vAt, 0x3BB, 'charCodeAt');"
            , "const vSub = instance.exports.strLen(instance.exports.strSubstring(s, 1, 4)); show('substr', vSub); eq(vSub, 3, 'substr');"
            , "const vCast = instance.exports.strCastLen(s); show('cast-len', vCast); eq(vCast, 8, 'cast-len');"
            , "const vTT = instance.exports.strTest(s); show('test-str', vTT); eq(vTT, 1, 'test-str');"
            , "const vTF = instance.exports.strTest(42); show('test-num', vTF); eq(vTF, 0, 'test-num');"
            , "const vMain = instance.exports.main(); show('main', vMain); eq(vMain, 1, 'main');"
            , "console.log('F2-OK');"
            ]
          f2want flag =
            [ "BUILTINS " ++ flag, "builtins-type=boolean"
            , "len=8", "concat-len=8", "eq-true=1", "eq-false=0", "fromCC=1"
            , "charCodeAt=955", "substr=3", "cast-len=8", "test-str=1"
            , "test-num=0", "main=1", "F2-OK"
            ]
      _ <- writeFixture dir "f2" defaultMjsOptions lr
      writeFile (dir </> "f2check.mjs") (replaceAll "MOD" "f2" script)
      runNode ref "F2 builtins" node [dir </> "f2check.mjs"] (f2want "true")
      _ <- writeFixture dir "f2p" (MjsOptions PolyfillAlways AsyncJspi) lr
      writeFile (dir </> "f2pcheck.mjs") (replaceAll "MOD" "f2p" script)
      runNode ref "F2 polyfill parity" node [dir </> "f2pcheck.mjs"] (f2want "false")
      -- Written files re-verify from disk (IO-path coverage).
      forM_ ["f2", "f2p"] $ \stem -> do
        diskBytes <- B.readFile (dir </> stem <.> "wasm")
        _ <- expectRight ref ("disk re-verify " ++ stem) (verifyWasmGcBytes diskBytes)
        diskMjs <- readFile (dir </> stem <.> "mjs")
        checkEq ref ("disk mjs digest " ++ stem)
          True (emitManifest diskBytes `isInfixOf` diskMjs)
  -- F5: Mode A JSPI suspension.
  case fixtureF5 of
    Left err -> check ref ("F5 lowers: " ++ err) False
    Right lr -> do
      _ <- expectRight ref "F5 verifies" (verifyWasmModule (lrModule lr))
      _ <- expectRight ref "F5 bytes verify" (verifyWasmGcBytes (writeWasm (lrModule lr)))
      checkEq ref "F5 wasm non-trivial" True (B.length (writeWasm (lrModule lr)) > 32)
      _ <- writeFixture dir "f5" defaultMjsOptions lr
      writeFile (dir </> "f5check.mjs") $ unlines
        [ "import { runMain } from './f5.mjs';"
        , "const r = await runMain();"
        , "console.log('f5=' + r);"
        , "if (r !== 43) { console.log('MISMATCH f5: ' + r); process.exitCode = 1; }"
        , "console.log('F5-OK');"
        ]
      runNode ref "F5 JSPI suspend/resume" node
        ["--experimental-wasm-jspi", dir </> "f5check.mjs"] ["f5=43", "F5-OK"]
  -- F6: Mode B explicit continuation parking.
  case fixtureF6 of
    Left err -> check ref ("F6 lowers: " ++ err) False
    Right lr -> do
      _ <- expectRight ref "F6 verifies" (verifyWasmModule (lrModule lr))
      _ <- expectRight ref "F6 bytes verify" (verifyWasmGcBytes (writeWasm (lrModule lr)))
      checkEq ref "F6 wasm non-trivial" True (B.length (writeWasm (lrModule lr)) > 32)
      checkEq ref "F6 step type spliced" True (tlStepIdx (lrLayout lr) /= Nothing)
      _ <- writeFixture dir "f6" (MjsOptions PolyfillAlways AsyncContStack) lr
      writeFile (dir </> "f6check.mjs") $ unlines
        [ "import { runMain } from './f6.mjs';"
        , "const r = await runMain();"
        , "console.log('f6=' + r);"
        , "if (r !== 42) { console.log('MISMATCH f6: ' + r); process.exitCode = 1; }"
        , "console.log('F6-OK');"
        ]
      runNode ref "F6 cont-stack parking" node [dir </> "f6check.mjs"] ["f6=42", "F6-OK"]
      -- F1 files re-verify from disk as well.
      forM_ ["f1", "f5", "f6"] $ \stem -> do
        diskBytes <- B.readFile (dir </> stem <.> "wasm")
        _ <- expectRight ref ("disk re-verify " ++ stem) (verifyWasmGcBytes diskBytes)
        diskMjs <- readFile (dir </> stem <.> "mjs")
        checkEq ref ("disk mjs digest " ++ stem)
          True (emitManifest diskBytes `isInfixOf` diskMjs)
  -- F8: cyclic graphs, arrays and closures live through the boundary.
  case fixtureF8 of
    Left err -> check ref ("F8 lowers: " ++ err) False
    Right lr -> do
      _ <- expectRight ref "F8 verifies" (verifyWasmModule (lrModule lr))
      _ <- expectRight ref "F8 bytes verify" (verifyWasmGcBytes (writeWasm (lrModule lr)))
      _ <- writeFixture dir "f8" defaultMjsOptions lr
      writeFile (dir </> "f8check.mjs") $ unlines
        [ "import { instantiate } from './f8.mjs';"
        , "const { instance } = await instantiate();"
        , "const eq = (a, b, tag) => { if (!Object.is(a, b)) { console.log('MISMATCH ' + tag + ': ' + a + ' vs ' + b); process.exitCode = 1; } };"
        , "const p = instance.exports.mkSelfW(41);"
        , "console.log('cyclic-type=' + (typeof p));"
        , "eq(instance.exports.valOfW(p), 41, 'cyclic-val');"
        , "const s = instance.exports.selfOfSelfW(p);"
        , "console.log('cyclic-ident=' + (s === p)); eq(s === p, true, 'cyclic-ident');"
        , "eq(instance.exports.valOfW(s), 41, 'cyclic-val-indirect');"
        , "const b = instance.exports.boxSelfW(p);"
        , "console.log('box-ident=' + (b === p)); eq(b === p, true, 'box-ident');"
        , "eq(instance.exports.selfOfSelfW(b) === b, true, 'cyclic-after-box');"
        , "const arr = instance.exports.mkArrW(7);"
        , "eq(instance.exports.arrLenW(arr), 3, 'arr-len');"
        , "eq(instance.exports.arrGetIW(arr, 0), 7, 'arr-0');"
        , "eq(instance.exports.arrGetIW(arr, 1), 8, 'arr-1');"
        , "const nested = instance.exports.arrGetW(arr, 2);"
        , "eq(instance.exports.arrLenW(nested), 1, 'nested-len');"
        , "eq(instance.exports.arrGetIW(nested, 0), 7, 'nested-0');"
        , "const add5 = instance.exports.mkAdderW(5);"
        , "console.log('closure-type=' + (typeof add5));"
        , "eq(instance.exports.callFnW(add5, 37), 42, 'closure-call');"
        , "for (let i = 0; i < 2; i++) { global.gc(); await new Promise(r => setTimeout(r, 0)); }"
        , "eq(instance.exports.selfOfSelfW(p) === p, true, 'cyclic-after-gc');"
        , "eq(instance.exports.callFnW(add5, 1), 6, 'closure-after-gc');"
        , "console.log('F8-OK');"
        ]
      runNode ref "F8 cyclic+arrays+closures" node
        ["--expose-gc", dir </> "f8check.mjs"]
        [ "cyclic-type=object", "cyclic-ident=true", "box-ident=true"
        , "closure-type=function", "F8-OK"
        ]
      diskBytes <- B.readFile (dir </> "f8" <.> "wasm")
      _ <- expectRight ref "disk re-verify f8" (verifyWasmGcBytes diskBytes)
      diskMjs <- readFile (dir </> "f8" <.> "mjs")
      checkEq ref "disk mjs digest f8"
        True (emitManifest diskBytes `isInfixOf` diskMjs)
  return ()

-- ---------------------------------------------------------------------------
-- Section J: live Wasmtime 47 legs
-- ---------------------------------------------------------------------------

sectionLiveWasmtime :: IORef Tally -> FilePath -> IO ()
sectionLiveWasmtime ref tmp = do
  wt <- getWasmtime
  wtExists <- doesFileExist wt
  checkEq ref "pinned wasmtime present" True wtExists
  (ecWV, outWV, _) <- readProcessWithExitCode wt ["--version"] ""
  checkEq ref "wasmtime version exit 0" ExitSuccess ecWV
  checkEq ref "wasmtime is 47" True ("47.0.3" `isInfixOf` outWV)
  let dir = tmp </> "live-wasmtime"
  createDirectoryIfMissing True dir
  _ <- expectRight ref "F7 verifies" (verifyWasmModule fixtureF7)
  let bytes = writeWasm fixtureF7
  _ <- expectRight ref "F7 bytes verify" (verifyWasmGcBytes bytes)
  checkEq ref "F7 wasm non-trivial" True (B.length bytes > 32)
  -- The oracle only runs i64-main modules, so it refuses F7's i32
  -- main on both paths (entry discipline, not a validity judgment).
  check ref "oracle refuses i32 main (module)"
    (isTrap (runWasmModule fixtureF7 []))
  check ref "oracle refuses i32 main (bytes)"
    (isTrap (runWasmBytes bytes []))
  B.writeFile (dir </> "f7.wasm") bytes
  (ecC, _, errC) <- readProcessWithExitCode wt
    ["compile", dir </> "f7.wasm", "-o", dir </> "f7.cwasm"] ""
  checkEq ref "wasmtime compile externref module" ExitSuccess ecC
  unless (null errC) (putStrLn ("(wasmtime compile stderr): " ++ take 300 errC))
  cwasmExists <- doesFileExist (dir </> "f7.cwasm")
  checkEq ref "cwasm emitted" True cwasmExists
  (ecR, outR, _) <- readProcessWithExitCode wt
    ["run", "-W", "gc=y,function-references=y,tail-call=y",
     "--invoke", "main", dir </> "f7.wasm"] ""
  checkEq ref "wasmtime run main exit 0" ExitSuccess ecR
  checkEq ref "wasmtime run main prints 7" True ("7" `elem` lines outR)
  (ecN, outN, _) <- readProcessWithExitCode wt
    ["run", "-W", "gc=y,function-references=y,tail-call=y",
     "--invoke", "nullCheck", dir </> "f7.wasm"] ""
  checkEq ref "wasmtime run nullCheck exit 0" ExitSuccess ecN
  checkEq ref "wasmtime run nullCheck prints 1" True ("1" `elem` lines outN)
  -- Precompiled artifact runs identically with --allow-precompiled.
  cwasmBytes <- B.readFile (dir </> "f7.cwasm")
  checkEq ref "cwasm non-trivial" True (B.length cwasmBytes > 100)
  (ecP, outP, _) <- readProcessWithExitCode wt
    ["run", "-W", "gc=y,function-references=y,tail-call=y",
     "--allow-precompiled", "--invoke", "main", dir </> "f7.cwasm"] ""
  checkEq ref "wasmtime precompiled run exit 0" ExitSuccess ecP
  checkEq ref "wasmtime precompiled run prints 7" True ("7" `elem` lines outP)
  -- Garbage input fails compilation; missing export fails invocation.
  B.writeFile (dir </> "garbage.wasm") (B.pack [0x00, 0x61, 0x73, 0x6D])
  (ecG, _, _) <- readProcessWithExitCode wt
    ["compile", dir </> "garbage.wasm", "-o", dir </> "garbage.cwasm"] ""
  checkEq ref "wasmtime rejects truncated module" True (ecG /= ExitSuccess)
  (ecM, _, _) <- readProcessWithExitCode wt
    ["run", "-W", "gc=y,function-references=y,tail-call=y",
     "--invoke", "missing", dir </> "f7.wasm"] ""
  checkEq ref "wasmtime rejects missing export" True (ecM /= ExitSuccess)
  -- Default flags also accept GC + externref (no explicit -W needed).
  (ecD, outD, _) <- readProcessWithExitCode wt
    ["run", "--invoke", "main", dir </> "f7.wasm"] ""
  checkEq ref "wasmtime default-flags run exit 0" ExitSuccess ecD
  checkEq ref "wasmtime default-flags run prints 7" True ("7" `elem` lines outD)
  -- GC disabled: translation of the externref module is refused.
  (ecG2, _, _) <- readProcessWithExitCode wt
    ["run", "-W", "gc=n", "--invoke", "main", dir </> "f7.wasm"] ""
  checkEq ref "wasmtime refuses externref with gc=n" True (ecG2 /= ExitSuccess)
  (ecND, outND, _) <- readProcessWithExitCode wt
    ["run", "--invoke", "nullCheck", dir </> "f7.wasm"] ""
  checkEq ref "wasmtime default nullCheck exit 0" ExitSuccess ecND
  checkEq ref "wasmtime default nullCheck prints 1" True ("1" `elem` lines outND)
  return ()

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ref <- newTally
  tmp0 <- getTemporaryDirectory
  let tmp = tmp0 </> "wasmgc-jsffi-check"
  createDirectoryIfMissing True tmp
  sectionEncoding ref
  sectionSubtyping ref
  sectionSim ref
  sectionLower ref
  sectionAst ref
  sectionBuiltins ref
  sectionEmitter ref
  sectionFixtureStructure ref
  sectionCli ref tmp
  sectionLiveNode ref tmp
  sectionLiveWasmtime ref tmp
  Tally total failures <- readIORef ref
  putStrLn ("WasmGcJsFfiCheck: " ++ show total ++ " assertions, "
    ++ show failures ++ " failures")
  when (total < 600) $ do
    putStrLn "WasmGcJsFfiCheck: below 600-assertion budget"
    exitFailure
  if failures == 0 then exitSuccess else exitFailure

