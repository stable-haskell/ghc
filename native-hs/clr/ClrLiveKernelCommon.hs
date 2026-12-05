-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Shared contract for the genuine live-CLR kernels.
--
-- Every benchmark cell and NoFib program is a 'RealKernel': a complete
-- CIL assembly (built by 'mkTimedAssembly' over the kernel's own
-- @Bench.Program@ type, which must supply static @Run() -> int64@ and
-- @PrintOracle() -> void@ methods) plus a genuine Haskell oracle source
-- (built by 'mkNativeSource' over kernel-specific code defining
-- @run :: Int64@ and @printOracle :: IO ()@).
--
-- Measurement protocol (identical on both sides):
--
-- * @--single@: evaluate once, print exactly the oracle stdout lines.
-- * default: print the oracle lines, then @---TIMING---@, then
--   @acc@ (sum of the 5 timed results, keeping the loop live), then
--   5 per-iteration nanosecond lines. 5 untimed warmup iterations
--   precede the 5 timed ones. Only pre-delimiter lines are oracle.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveKernelCommon
  ( RealKernel (..)
  , writeI32Site
  , writeI64Site
  , writeStrSite
  , strEqSite
  , getTimestampSite
  , getFrequencySite
  , progRef
  , runSite
  , printOracleSite
  , printU64Site
  , staticMethod
  , staticUcoMethod
  , mkTimedAssembly
  , mkNativeSource
  , mkNativeSourceB10
  , isTopDeclB10
  , partitionTopB10
  , unlinesB10
  , timingDelimiter
  ) where

import Data.List (isPrefixOf)
import Data.Word (Word32)
import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilEntryPoint (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ConvKind (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , rtConsole
  , rtStopwatch
  , rtString
  , version0000
  )

-- | One genuine kernel: CIL side plus native oracle side.
data RealKernel = RealKernel
  { rkBenchmark :: String
    -- ^ Suite benchmark id (cells) or NoFib benchmark name.
  , rkVariant :: String
    -- ^ Suite variant, or @"program"@ for NoFib kernels.
  , rkApp :: String
    -- ^ Assembly\/binary base name.
  , rkProgram :: CilTypeDef
    -- ^ The @Bench.Program@ type: must carry static @Run@ and
    -- @PrintOracle@ (extra helpers allowed). 'mkTimedAssembly'
    -- appends @PrintU64@ and the timed @Main@.
  , rkExtraTypes :: [CilTypeDef]
    -- ^ Additional kernel types (nodes, closures, frames, ...).
  , rkAssembly :: CilAssembly
    -- ^ Complete assembly with entry point (via 'mkTimedAssembly').
  , rkNativeSource :: String
    -- ^ Full genuine Haskell oracle source (via 'mkNativeSource').
  , rkExpectedStdout :: String
    -- ^ Exact oracle stdout lines, LF-terminated (== corpus).
  } deriving (Eq, Show)

-- | Reference to the program type defined in each kernel assembly.
progRef :: CilTypeRef
progRef = CilTypeRef Nothing "Bench" "Program"

-- | @System.Console.WriteLine(int32)@.
writeI32Site :: CallSite
writeI32Site = CallSite rtConsole "WriteLine" False [] TVoid [TInt32]

-- | @System.Console.WriteLine(int64)@.
writeI64Site :: CallSite
writeI64Site = CallSite rtConsole "WriteLine" False [] TVoid [TInt64]

-- | @System.Console.WriteLine(string)@.
writeStrSite :: CallSite
writeStrSite = CallSite rtConsole "WriteLine" False [] TVoid [TString]

-- | @System.String.op_Equality(string,string) -> bool@.
strEqSite :: CallSite
strEqSite = CallSite rtString "op_Equality" False [] TBool [TString, TString]

-- | @System.Diagnostics.Stopwatch.GetTimestamp()@.
getTimestampSite :: CallSite
getTimestampSite = CallSite rtStopwatch "GetTimestamp" False [] TInt64 []

-- | @System.Diagnostics.Stopwatch.Frequency@ static readonly field.
getFrequencySite :: FieldRefSite
getFrequencySite = FieldRefSite rtStopwatch "Frequency" TInt64

-- | Local @Run() -> int64@ call site.
runSite :: CallSite
runSite = CallSite progRef "Run" False [] TInt64 []

-- | Local @PrintOracle() -> void@ call site.
printOracleSite :: CallSite
printOracleSite = CallSite progRef "PrintOracle" False [] TVoid []

-- | Local @PrintU64(int64) -> void@ call site (unsigned rendering).
printU64Site :: CallSite
printU64Site = CallSite progRef "PrintU64" False [] TVoid [TInt64]

-- | Static method with writer-computed max stack and no P/Invoke.
staticMethod :: String -> CilType -> [(String, CilType)] -> [CilLocal] -> [CilInstr] -> CilMethod
staticMethod name ret params locals body =
  CilMethod name ret params True True False True locals Nothing body Nothing False

-- | Static method callable from native code via @ldftn@: the writer
-- emits @UnmanagedCallersOnlyAttribute@ on its @MethodDef@ row.
staticUcoMethod :: String -> CilType -> [(String, CilType)] -> [CilLocal] -> [CilInstr] -> CilMethod
staticUcoMethod name ret params locals body =
  CilMethod name ret params True True False True locals Nothing body Nothing True

-- | The stdout delimiter separating oracle lines from timing lines.
timingDelimiter :: String
timingDelimiter = "---TIMING---"

-- | @PrintU64(int64)@: render the 64 bits as unsigned decimal
-- via @div.un@\/@rem.un@ by 10 into a 20-char buffer and the
-- @String(char[],int,int)@ constructor.
printU64MethodFull :: CilMethod
printU64MethodFull = staticMethod "PrintU64" TVoid [("x", TInt64)]
  [ CilLocal TInt64 False            -- 0: x (unsigned bits)
  , CilLocal TInt32 False            -- 1: i
  , CilLocal (TSzArray TChar) False  -- 2: buf
  ]
  [ ILdArg 0, ILdcI8 0, ICeq, IBrFalse (Label "nz")
  , ILdStr "0", ICall writeStrSite, IRet
  , ILabel (Label "nz")
  , ILdArg 0, IStLoc 0
  , ILdcI4 20, INewArr TChar, IStLoc 2
  , ILdcI4 20, IStLoc 1
  , ILabel (Label "loop")
  , ILdLoc 1, ILdcI4 1, ISub, IStLoc 1
  , ILdLoc 2, ILdLoc 1
  , ILdLoc 0, ILdcI8 10, IRemUn, IConv ConvI4, ILdcI4 48, IAdd, IConv ConvU2
  , IStElem ElemI2
  , ILdLoc 0, ILdcI8 10, IDivUn, IStLoc 0
  , ILdLoc 0, ILdcI8 0, ICeq, IBrFalse (Label "loop")
  , ILdLoc 2, ILdLoc 1, ILdcI4 20, ILdLoc 1, ISub
  , INewObj (CallSite rtString ".ctor" True [] TVoid [TSzArray TChar, TInt32, TInt32])
  , ICall writeStrSite
  , IRet
  ]

-- | The timed entry point. Locals: acc(0), t0(1), t1(2),
-- d0..d4(3..7), freq(8), all int64.
timedMainMethod :: CilMethod
timedMainMethod = CilMethod "Main" TVoid [("args", TSzArray TString)]
  True True False True (replicate 9 (CilLocal TInt64 False)) Nothing
  ( -- if (args.Length == 1 && args[0] == "--single") { PrintOracle(); return; }
    [ ILdArg 0, ILdLen, ILdcI4 1, ICeq, IBrFalse (Label "run")
    , ILdArg 0, ILdcI4 0, ILdElem ElemRef, ILdStr "--single"
    , ICall strEqSite, IBrFalse (Label "run")
    , ICall printOracleSite, IRet
    , ILabel (Label "run")
    -- official oracle print, then the delimiter
    , ICall printOracleSite
    , ILdStr timingDelimiter, ICall writeStrSite
    -- 5 untimed warmup iterations
    , ICall runSite, IPop
    , ICall runSite, IPop
    , ICall runSite, IPop
    , ICall runSite, IPop
    , ICall runSite, IPop
    -- cached frequency
    , ILdSFld getFrequencySite, IStLoc 8
    ]
    ++ timedIter 3 ++ timedIter 4 ++ timedIter 5
    ++ timedIter 6 ++ timedIter 7 ++
    [ -- acc then the 5 per-iteration ns lines
      ILdLoc 0, ICall writeI64Site
    , ILdLoc 3, ICall writeI64Site
    , ILdLoc 4, ICall writeI64Site
    , ILdLoc 5, ICall writeI64Site
    , ILdLoc 6, ICall writeI64Site
    , ILdLoc 7, ICall writeI64Site
    , IRet
    ])
  Nothing False
  where
    -- | One timed iteration storing ns into local @slot@.
    timedIter :: Word32 -> [CilInstr]
    timedIter slot =
      [ ICall getTimestampSite, IStLoc 1
      , ICall runSite
      , ILdLoc 0, IAdd, IStLoc 0
      , ICall getTimestampSite, IStLoc 2
      , ILdLoc 2, ILdLoc 1, ISub
      , ILdcI8 1000000000, IMul
      , ILdLoc 8, IDiv, IStLoc slot
      ]

-- | Build the complete assembly: the kernel's @Bench.Program@ type
-- (supplying @Run@\/@PrintOracle@) plus @PrintU64@ and the timed
-- @Main@, with the entry point set.
mkTimedAssembly :: String -> CilTypeDef -> [CilTypeDef] -> CilAssembly
mkTimedAssembly app program extras = CilAssembly
  app
  version0000
  (programWithMain : extras)
  (Just (CilEntryPoint "Bench" "Program" "Main"))
  where
    programWithMain = program
      { tdMethods = tdMethods program ++ [printU64MethodFull, timedMainMethod] }

-- Imports needed by every native oracle, including the Tier-3
-- concurrency kernels (atomic-primops-cas, mvar-pingpong,
-- stm-contended-bank, thread-ring, thread-enumerate, the
-- exception-catch-unwind pair) and the FFI kernels (downcall
-- callback, foreignptr finalizer). Unused imports only warn: oracle
-- builds run without @-Werror@.
nativeImports :: [String]
nativeImports =
  [ "import qualified Data.ByteString as BS"
  , "import qualified Data.ByteString.Builder as BB"
  , "import qualified Data.ByteString.Lazy as BL"
  , "import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId, threadDelay, throwTo, yield)"
  , "import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, swapMVar, takeMVar, tryPutMVar, tryTakeMVar)"
  , "import Control.Concurrent.STM (STM, TVar, atomically, newTVar, newTVarIO, orElse, readTVar, readTVarIO, retry, writeTVar)"
  , "import Control.Exception (AsyncException (..), ErrorCall (..), Handler (..), IOException (..), SomeException, bracket, bracket_, catch, catches, evaluate, finally, fromException, mask, mask_, throw, throwIO, toException, try, uninterruptibleMask)"
  , "import Control.Monad (forM, forM_, replicateM, replicateM_, unless, void, when)"
  , "import Data.Array (Array, listArray, (!), (//), elems)"
  , "import Data.Bits (Bits (..), FiniteBits (..), xor, popCount, countLeadingZeros, countTrailingZeros)"
  , "import Data.Char (chr, ord)"
  , "import Data.IORef (IORef, atomicModifyIORef, atomicModifyIORef', modifyIORef, modifyIORef', newIORef, readIORef, writeIORef)"
  , "import Data.Int (Int8, Int16, Int32, Int64)"
  , "import Data.List (foldl')"
  , "import Data.Word (Word8, Word16, Word32, Word64, byteSwap32, byteSwap64)"
  , "import Foreign.Concurrent (newForeignPtr)"
  , "import Foreign.ForeignPtr (FinalizerPtr, ForeignPtr, addForeignPtrFinalizer, finalizeForeignPtr, newForeignPtr_, touchForeignPtr, withForeignPtr)"
  , "import Foreign.Ptr (FunPtr, Ptr, nullFunPtr, nullPtr)"
  , "import GHC.Conc (listThreads)"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , "import System.IO.Unsafe (unsafePerformIO)"
  , "import System.Timeout (timeout)"
  ]

-- | Build the full genuine Haskell oracle source from kernel code
-- defining @run :: Int64@ (one canonical evaluation) and
-- @printOracle :: IO ()@ (exact expected lines).
--
-- Top-level type\/FFI declarations (@data@, @newtype@, @type@,
-- @foreign@) stay at module scope; value bindings live inside a
-- @NOINLINE@ runtime-salted @runOnce@ helper compiled under
-- @-fno-full-laziness -fno-cse@ so GHC neither constant-folds across
-- the timing boundary nor memoizes @run@ as a top-level CAF after
-- iteration 1.
mkNativeSource :: String -> String
mkNativeSource = mkNativeSourceB10

-- | Top-level type\/FFI declaration probe: stays at module scope.
-- (see Note [Tier10 B3 Oracle Builders]).
isTopDeclB10 :: String -> Bool
isTopDeclB10 s =
  any (`isPrefixOf` s) ["data ", "newtype ", "type ", "foreign "]

-- | Single-pass partition of kernel lines into top-level
-- declarations and value bindings, preserving order behind the
-- exact legacy @(filter, filter-not)@ pair shape: one 'foldr'
-- replaces the two full traversals
-- (see Note [Tier10 B3 Oracle Builders]).
partitionTopB10 :: [String] -> ([String], [String])
partitionTopB10 = foldr step ([], [])
  where
    step :: String -> ([String], [String]) -> ([String], [String])
    step s (tops, vals)
      | isTopDeclB10 s = (s : tops, vals)
      | otherwise = (tops, s : vals)

-- | Difference-list line rendering, value-identical to 'unlines'.
-- (see Note [Tier10 B3 Oracle Builders]).
unlinesB10 :: [String] -> ShowS
unlinesB10 [] = id
unlinesB10 (l : rest) = showString l . showChar '\n' . unlinesB10 rest

-- | Difference-list oracle source behind the exact legacy string
-- shape: one right-nested 'ShowS' composition replaces the @unlines@
-- build over the @(++)@-assembled line list
-- (see Note [Tier10 B3 Oracle Builders]).
mkNativeSourceB10 :: String -> String
mkNativeSourceB10 kernelCode = unlinesB10 sourceLines ""
  where
    (topDecls, valDecls) = partitionTopB10 (lines kernelCode)
    indent4 :: String -> String
    indent4 s = if null s then "" else "    " ++ s
    -- Shared across both splices below: the legacy shape mapped the
    -- value bindings twice (see Note [B3 CLR Runner Perf] in
    -- 'ClrLiveRunner').
    indented :: [String]
    indented = map indent4 valDecls
    sourceLines :: [String]
    sourceLines =
      [ "-- SPDX-License-Identifier: Apache-2.0"
      , "{-# OPTIONS_GHC -fno-full-laziness -fno-cse #-}"
      , "{-# LANGUAGE BangPatterns, ForeignFunctionInterface, ScopedTypeVariables #-}"
      , "-- Genuine native oracle: same kernel, in-process warmup+timed loop."
      , "module Main (main) where"
      , ""
      ]
      ++ nativeImports
      ++ (if null topDecls then [] else "" : topDecls)
      ++ [ ""
         , "{-# NOINLINE runOnce #-}"
         , "runOnce :: Int64 -> IO Int64"
         , "runOnce !salt = do"
         , "  v <- evaluate run"
         , "  return (v + salt)"
         , "  where"
         ]
      ++ indented
      ++ [ ""
         , "{-# NOINLINE printOracleTop #-}"
         , "printOracleTop :: IO ()"
         , "printOracleTop = printOracle"
         , "  where"
         ]
      ++ indented
      ++ [ ""
         , "main :: IO ()"
         , "main = do"
         , "  args <- getArgs"
         , "  let !saltBase = fromIntegral (length args) :: Int64"
         , "  case args of"
         , "    [\"--single\"] -> printOracleTop"
         , "    _ -> do"
         , "      printOracleTop"
         , "      putStrLn \"---TIMING---\""
         , "      mapM_ (\\(i :: Int) -> runOnce (saltBase * fromIntegral i) >> return ()) [1 .. 5]"
         , "      let go :: Int -> Int64 -> [Word64] -> IO (Int64, [Word64])"
         , "          go 0 acc dts = return (acc, reverse dts)"
         , "          go k acc dts = do"
         , "            t0 <- getMonotonicTimeNSec"
         , "            v <- runOnce (saltBase * fromIntegral k)"
         , "            t1 <- getMonotonicTimeNSec"
         , "            go (k - 1) (acc + v) ((t1 - t0) : dts)"
         , "      (acc, dts) <- go 5 0 []"
         , "      print acc"
         , "      mapM_ print dts"
         ]

-- Note [Tier10 B3 Oracle Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'isTopDeclB10', 'partitionTopB10', 'unlinesB10', and
-- 'mkNativeSourceB10' are the Tier-10 linearizations of the oracle
-- source builder: one 'foldr' partition replaces the two full
-- @filter@ traversals, and one right-nested 'ShowS' composition
-- replaces the @unlines@ build over the @(++)@-assembled line
-- list. All four are benchmark-agnostic (INV-QUAL-006): they split
-- on declaration prefixes only and carry no per-kernel paths. The
-- legacy 'mkNativeSource' delegates, so every existing caller
-- observes byte-identical oracle sources. The canonical MSTG->CIL
-- lowering path is untouched (INV-TEST-004).
