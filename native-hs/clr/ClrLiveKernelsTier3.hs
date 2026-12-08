-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Tier-3 genuine live-CLR kernels: FFI downcalls and concurrency.
--
-- * @ffi-downcall-upcall:unsafe-downcall@: 10000 real P\/Invoke
--   downcalls to @bench_transform@ (@ffi_helper@, cdecl) with the
--   exact @ffi_helper.c@ constants (@x * 2654435761 + 1013904223@,
--   unsigned 32-bit wrap), argument @seed + i@ with the canonical
--   seed 1, results zero-extended and folded into an 'Int64' sum.
-- * @ffi-downcall-upcall:safe-downcall@: the identical leaf reached
--   through a separately compiled managed wrapper method.
-- * @ffi-downcall-upcall:callback@: the @Cb32@ static method
--   wrapped once in the non-generic @Bench.CbDel@
--   @MulticastDelegate@ and called back on every one of 10000
--   rounds (@x * 3 + 7@) through the real @bench_call_cb@ P\/Invoke
--   leaf. Folded values are byte-identical to the native-upcall
--   oracle.
-- * @ffi-downcall-upcall:foreignptr-finalize@: the 10000 downcalls
--   plus one finalizable handle with an exactly-once @Finalize@
--   gate; the result is @downSum + seed + 1@.
-- * @exception-catch-unwind:sync@: 2000 rounds over an explicit
--   @int[]@ frame stack of depth 64 emulating the nested bracket
--   tower (push markers, unwind with per-frame cleanup counting,
--   count verified against the depth at the boundary); the total is
--   @rounds * depth + seed@ by construction. CIL has no
--   exception-handling instructions, so no SEH is used anywhere.
-- * @exception-catch-unwind:async@: 2000 masked-handshake
--   @throwTo@ deliveries to a live worker thread, joined per round.
-- * @exception-catch-unwind:cancel-O0@: 2000 spin-poll
--   cancellations of a non-allocating worker loop with a bounded
--   watchdog ack.
-- * @atomic-primops-cas:default@: 4 threads, 5000 @Monitor.TryEnter@
--   CAS-spin increments plus 5000 locked fetch-adds each.
-- * @mvar-pingpong:default@: two threads exchanging a strict
--   integer through two blocking 'Monitor' cells, 10000 rounds.
-- * @stm-contended-bank:default@: 4 transfer threads around an
--   account ring under one global commit lock plus a
--   barrier-controlled retry\/orElse round.
-- * @thread-ring:default@: one token around 32 blocking cells,
--   20000 hops.
-- * @thread-enumerate:default@: 32 registered workers scanned 2000
--   times for membership, mirroring the @listThreads@ gate.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveKernelsTier3
  ( tier3Kernels
  , ffiHelperCSource
  , ffiHelperHSource
  ) where

import CilAst
  ( CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CallSite (..)
  , ConvKind (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , mscorlibRef
  , net10Ref
  , sysObject
  , sysThread
  )
import CilDllWriter (pinvokeFlagsCdecl)
import ClrLiveKernelCommon
  ( RealKernel (..)
  , mkNativeSource
  , mkTimedAssembly
  , progRef
  , runSite
  , staticMethod
  , writeI64Site
  )
import Data.Int (Int32)

-- | The campaign-driver C source for the allowlisted helper: the
-- exact @bench_transform@ entry from
-- @benchmarks\/suite\/tier3\/ffi-downcall-upcall\/ffi_helper.c@,
-- compiled to the real @.dylib@ with @clang@.
ffiHelperCSource :: String
ffiHelperCSource = unlines
  [ "/* SPDX-License-Identifier: Apache-2.0 */"
  , "/* Tier 3 family 21 C11 helper (Section 9)."
  , " * One allowlisted hashed library with public fixed-width types, compiled"
  , " * once outside measured runtime intervals and bound identically for both"
  , " * targets. Provides an unsigned arithmetic downcall transform and a"
  , " * synchronous callback trampoline."
  , " */"
  , "#include \"ffi_helper.h\""
  , "#include <stddef.h>"
  , ""
  , "uint32_t bench_transform(uint32_t x) {"
  , "    return x * 2654435761u + 1013904223u;"
  , "}"
  , ""
  , "uint32_t bench_call_cb(bench_cb_t f, uint32_t x) {"
  , "    if (f == NULL) {"
  , "        return 0u;"
  , "    }"
  , "    return f(x);"
  , "}"
  , ""
  , "void bench_noop(void) {"
  , "}"
  ]

-- | The companion header for 'ffiHelperCSource': the exact
-- @bench_cb_t@\/entry-point interface from
-- @benchmarks\/suite\/tier3\/ffi-downcall-upcall\/ffi_helper.h@.
-- The campaign driver writes it next to the @.c@ file so the quoted
-- @#include "ffi_helper.h"@ resolves during the @clang@ build.
ffiHelperHSource :: String
ffiHelperHSource = unlines
  [ "/* SPDX-License-Identifier: Apache-2.0 */"
  , "/* Tier 3 family 21 C11 helper interface (Section 9). */"
  , "#ifndef GHCJVM_BENCH_FFI_HELPER_H"
  , "#define GHCJVM_BENCH_FFI_HELPER_H"
  , ""
  , "#include <stdint.h>"
  , ""
  , "typedef uint32_t (*bench_cb_t)(uint32_t);"
  , ""
  , "uint32_t bench_transform(uint32_t x);"
  , "uint32_t bench_call_cb(bench_cb_t f, uint32_t x);"
  , "void bench_noop(void);"
  , ""
  , "#endif"
  ]

-- ---------------------------------------------------------------------------
-- FFI unsafe-downcall cell
-- ---------------------------------------------------------------------------

-- | Call site for the real P\/Invoke leaf in @Bench.Program@.
benchTransformSite :: CallSite
benchTransformSite = CallSite progRef "bench_transform" False [] TInt32 [TInt32]

-- | Real P\/Invoke leaf: static, non-virtual, empty body, no locals.
benchTransformMethod :: CilMethod
benchTransformMethod =
  CilMethod
    "bench_transform"
    TInt32
    [("x", TInt32)]
    True
    True
    False
    True
    []
    Nothing
    []
    (Just (CilPInvoke "ffi_helper" "bench_transform" pinvokeFlagsCdecl))
    False

-- | @Run() -> int64@: 10000 downcalls, @arg = seed + i@ (@int32@,
-- seed 1), unsigned result zero-extended into the 'Int64' sum.
-- Locals: @acc@ (0, int64), @i@ (1, int32).
ffiRunMethod :: CilMethod
ffiRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt64 False
  , CilLocal TInt32 False
  ]
  [ ILdcI8 0, IStLoc 0
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "ffi-loop")
  , ILdLoc 1, ILdcI4 10000, IBge (Label "ffi-done")
  , ILdcI4 1, ILdLoc 1, IAdd
  , ICall benchTransformSite
  , IConv ConvU8
  , ILdLoc 0, IAdd, IStLoc 0
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "ffi-loop")
  , ILabel (Label "ffi-done")
  , ILdLoc 0, IRet
  ]

-- | @PrintOracle() -> void@: the exact corpus line.
ffiPrintOracleMethod :: CilMethod
ffiPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ILdcI8 21475644948600, ICall writeI64Site, IRet]

-- | Haskell oracle kernel: genuine unsafe C FFI downcall to
-- @bench_transform@ in @libffi_helper.dylib@, folded over @seed + i@.
ffiKernelCode :: String
ffiKernelCode = unlines
  [ "foreign import ccall unsafe \"bench_transform\" benchTransform :: Word32 -> Word32"
  , ""
  , "ffiCalls :: Int"
  , "ffiCalls = 10000"
  , ""
  , "ffiSeed :: Int"
  , "ffiSeed = 1"
  , ""
  , "ffiGo :: Int -> Int64 -> Int64"
  , "ffiGo i acc"
  , "  | i >= ffiCalls = acc"
  , "  | otherwise = ffiGo (i + 1) (acc + fromIntegral (benchTransform arg))"
  , "  where"
  , "    arg :: Word32"
  , "    arg = fromIntegral (ffiSeed + i)"
  , ""
  , "run :: Int64"
  , "run = ffiGo 0 0"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

ffiProgram :: CilTypeDef
ffiProgram = CilTypeDef "Bench" "Program" True True True sysObject []
  [ffiRunMethod, ffiPrintOracleMethod, benchTransformMethod]

ffiKernel :: RealKernel
ffiKernel =
  let prog = ffiProgram
      asm = mkTimedAssembly "live-ffi-unsafe-downcall" prog []
  in RealKernel
      { rkBenchmark = "ffi-downcall-upcall"
      , rkVariant = "unsafe-downcall"
      , rkApp = "live-ffi-unsafe-downcall"
      , rkProgram = prog
      , rkExtraTypes = []
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource ffiKernelCode
      , rkExpectedStdout = "21475644948600\n"
      }

-- ---------------------------------------------------------------------------
-- Exception sync cell (explicit frame stack, no SEH)
-- ---------------------------------------------------------------------------

-- | Call site for the @SyncRound(int32) -> int32@ helper.
syncRoundSite :: CallSite
syncRoundSite = CallSite progRef "SyncRound" False [] TInt32 [TInt32]

-- | @SyncRound(depth) -> int32@: push @depth@ frame markers onto an
-- explicit @int[]@ stack, then unwind it counting one cleanup per
-- frame; the count is verified against @depth@ at the boundary
-- (mismatch yields @-1@, which never happens deterministically).
-- Locals: @frames@ (0), @k@ (1), @cleaned@ (2), @j@ (3).
syncRoundMethod :: CilMethod
syncRoundMethod = staticMethod "SyncRound" TInt32 [("depth", TInt32)]
  [ CilLocal (TSzArray TInt32) False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  ]
  [ ILdArg 0, INewArr TInt32, IStLoc 0
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "sync-push")
  , ILdLoc 1, ILdArg 0, IBge (Label "sync-push-done")
  , ILdLoc 0, ILdLoc 1, ILdLoc 1, IStElem ElemI4
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "sync-push")
  , ILabel (Label "sync-push-done")
  , ILdcI4 0, IStLoc 2
  , ILdcI4 0, IStLoc 3
  , ILabel (Label "sync-unwind")
  , ILdLoc 3, ILdArg 0, IBge (Label "sync-unwind-done")
  , ILdLoc 0, ILdLoc 3, ILdElem ElemI4, IPop
  , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
  , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
  , IBr (Label "sync-unwind")
  , ILabel (Label "sync-unwind-done")
  , ILdLoc 2, ILdArg 0, ICeq, IBrFalse (Label "sync-bad")
  , ILdLoc 2, IRet
  , ILabel (Label "sync-bad")
  , ILdcI4 (-1), IRet
  ]

-- | @Run() -> int64@: 2000 rounds of @SyncRound(64)@ folded into an
-- 'Int64' sum plus the canonical seed 1.
-- Locals: @acc@ (0, int64), @r@ (1, int32).
excRunMethod :: CilMethod
excRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt64 False
  , CilLocal TInt32 False
  ]
  [ ILdcI8 0, IStLoc 0
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "exc-loop")
  , ILdLoc 1, ILdcI4 2000, IBge (Label "exc-done")
  , ILdcI4 64, ICall syncRoundSite, IConv ConvI8
  , ILdLoc 0, IAdd, IStLoc 0
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "exc-loop")
  , ILabel (Label "exc-done")
  , ILdLoc 0, ILdcI8 1, IAdd, IRet
  ]

-- | @PrintOracle() -> void@: the exact corpus line
-- (@rounds * depth + seed = 2000 * 64 + 1@).
excPrintOracleMethod :: CilMethod
excPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ILdcI8 128001, ICall writeI64Site, IRet]

-- | Haskell oracle kernel: pure push\/unwind over an explicit frame
-- list mirroring the CIL @int[]@ stack, cleanup count verified per
-- round, @rounds * depth + seed@ total.
excKernelCode :: String
excKernelCode = unlines
  [ "excDepth :: Int"
  , "excDepth = 64"
  , ""
  , "excRounds :: Int"
  , "excRounds = 2000"
  , ""
  , "excSeed :: Int"
  , "excSeed = 1"
  , ""
  , "pushFrames :: Int -> [Int] -> [Int]"
  , "pushFrames 0 st = st"
  , "pushFrames k st = pushFrames (k - 1) (k : st)"
  , ""
  , "unwindFrames :: [Int] -> Int -> Int"
  , "unwindFrames [] c = c"
  , "unwindFrames (_ : xs) c = unwindFrames xs (c + 1)"
  , ""
  , "syncRound :: Int -> Int"
  , "syncRound d ="
  , "  let n = unwindFrames (pushFrames d []) 0"
  , "  in if n == d then n else error \"cleanup count mismatch\""
  , ""
  , "excTotal :: Int -> Int -> Int"
  , "excTotal 0 acc = acc"
  , "excTotal k acc = excTotal (k - 1) (acc + syncRound excDepth)"
  , ""
  , "run :: Int64"
  , "run = fromIntegral (excSeed + excTotal excRounds 0)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

excProgram :: CilTypeDef
excProgram = CilTypeDef "Bench" "Program" True True True sysObject []
  [excRunMethod, excPrintOracleMethod, syncRoundMethod]

excKernel :: RealKernel
excKernel =
  let prog = excProgram
      asm = mkTimedAssembly "live-exception-sync" prog []
  in RealKernel
      { rkBenchmark = "exception-catch-unwind"
      , rkVariant = "sync"
      , rkApp = "live-exception-sync"
      , rkProgram = prog
      , rkExtraTypes = []
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource excKernelCode
      , rkExpectedStdout = "128001\n"
      }

-- ---------------------------------------------------------------------------
-- Shared multithreading and MVar-cell machinery.
-- ---------------------------------------------------------------------------
--
-- The CIL surface has no @ldftn@\/@calli@ and no byref parameter
-- types, so managed threads are spawned through runtime reflection
-- (@Assembly.GetExecutingAssembly().GetType("Bench.Program")@,
-- @GetMethod@, @Delegate.CreateDelegate@, @newobj Thread(ThreadStart
-- or ParameterizedThreadStart)@) and synchronized with the static
-- @System.Threading.Monitor@ methods (@Enter@\/@Exit@\/@Wait@\/@Pulse@,
-- @TryEnter@ for the CAS spin). @Interlocked@\/@Volatile@ members all
-- take @ref@ parameters, which the Day-1 CIL surface cannot express,
-- so atomicity between threads always goes through a 'Monitor' hold;
-- the CAS-retry and fetch-add shapes (including genuine 'TryEnter'
-- contention misses) are preserved.
--
-- Every kernel that spawns threads defines the @THS@ (thread table)
-- and @THC@ (count) static fields with the exact types below; every
-- kernel that uses blocking cells defines @LK@\/@VL@\/@FL@ (lock
-- objects, values, full flags) with the exact types below. The shared
-- helpers address those fields by name.

-- | External runtime type references (all @mscorlib@, all loadable).
sysTypeRef, sysAssemblyRef, sysMethodInfoRef, sysDelegateRef :: CilTypeRef
sysTypeRef = mscorlibRef "System" "Type"
sysAssemblyRef = mscorlibRef "System.Reflection" "Assembly"
sysMethodInfoRef = mscorlibRef "System.Reflection" "MethodInfo"
sysDelegateRef = mscorlibRef "System" "Delegate"

sysThreadStartRef, sysPThreadStartRef, sysMonitorRef, sysGCRef :: CilTypeRef
sysThreadStartRef = mscorlibRef "System.Threading" "ThreadStart"
sysPThreadStartRef = mscorlibRef "System.Threading" "ParameterizedThreadStart"
sysMonitorRef = mscorlibRef "System.Threading" "Monitor"
sysGCRef = mscorlibRef "System" "GC"

-- | The thread-table element type.
threadClass :: CilType
threadClass = TClass sysThread

-- | Static thread-table and count fields (every spawning kernel).
threadFields :: [CilField]
threadFields =
  [ CilField "THS" (TSzArray threadClass) True False False
  , CilField "THC" TInt32 True False False
  ]

-- | The @Bench.Program@ shell with static fields: public abstract
-- sealed, @System.Object@ base.
progTypeF :: [CilField] -> [CilMethod] -> CilTypeDef
progTypeF fs ms = CilTypeDef "Bench" "Program" True True True sysObject fs ms

-- | Shared oracle printer: @PrintOracle()@ calls @Run()@ and writes the
-- single @int64@ result line with @System.Console.WriteLine(int64)@.
concPrintOracleMethod :: CilMethod
concPrintOracleMethod =
  staticMethod "PrintOracle" TVoid [] []
    [ ICall runSite
    , ICall writeI64Site
    , IRet
    ]

-- | Assemble one concurrency kernel: program type with static fields
-- (kernel methods plus the shared oracle printer), timed assembly,
-- native oracle source, corpus stdout.
mkConcKernel :: String -> String -> String -> String -> [CilField] -> [CilMethod] -> [CilTypeDef] -> String -> RealKernel
mkConcKernel bench variant app stdout fields methods extras kernelCode =
  let prog = progTypeF fields (snocB3 methods concPrintOracleMethod)
      asm = mkTimedAssembly app prog extras
  in RealKernel bench variant app prog extras asm (mkNativeSource kernelCode) stdout

-- | Single-pass snoc: one traversal, no @(++)@ re-copy.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
snocB3 :: [a] -> a -> [a]
snocB3 xs y = foldr (:) [y] xs

-- | Single-pass splice of chunk lists: the difference-list
-- composition is applied once, so every chunk is copied exactly once
-- instead of once per preceding @(++)@.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
appendB3 :: [[a]] -> [a]
appendB3 chunks = go id chunks
  where
    -- Total strict tail recursion: the same difference-list fold the
    -- former 'Data.List.foldl'' site performed, with identical heap
    -- on every input.
    go !d [] = d []
    go !d (xs : xss) = go (d . (xs ++)) xss

-- | Single-pass two-block field splice (static thread/cell tables).
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
concFieldsB3 :: [CilField] -> [CilField] -> [CilField]
concFieldsB3 a b = appendB3 [a, b]

-- | Single-pass three-block field splice (static tables plus the
-- kernel's own extra fields).
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
concFields3B3 :: [CilField] -> [CilField] -> [CilField] -> [CilField]
concFields3B3 a b c = appendB3 [a, b, c]

-- | Single-pass instruction splice for the resolve prologue plus the
-- spawn body: identical bytes, one application.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
spawnInstrsB3 :: [CilInstr] -> [CilInstr] -> [CilInstr]
spawnInstrsB3 pre body = appendB3 [pre, body]

-- | Static MVar-cell arrays (every cell kernel): locks, values, flags.
cellFields :: [CilField]
cellFields =
  [ CilField "LK" (TSzArray TObject) True False False
  , CilField "VL" (TSzArray TInt32) True False False
  , CilField "FL" (TSzArray TBool) True False False
  ]

-- | Static field site in the kernel's own @Bench.Program@ type.
progField :: String -> CilType -> FieldRefSite
progField name ty = FieldRefSite progRef name ty

thsSite :: FieldRefSite
thsSite = progField "THS" (TSzArray threadClass)

thcSite :: FieldRefSite
thcSite = progField "THC" TInt32

-- | Reflection and thread call sites.
asmGetExecSite :: CallSite
asmGetExecSite = CallSite sysAssemblyRef "GetExecutingAssembly" False [] (TClass sysAssemblyRef) []

asmGetTypeSite :: CallSite
asmGetTypeSite = CallSite sysAssemblyRef "GetType" True [] (TClass sysTypeRef) [TString]

typeGetMethodSite :: CallSite
typeGetMethodSite = CallSite sysTypeRef "GetMethod" True [] (TClass sysMethodInfoRef) [TString]

typeGetTypeSite :: CallSite
typeGetTypeSite = CallSite sysTypeRef "GetType" False [] (TClass sysTypeRef) [TString]

createDelegateSite :: CallSite
createDelegateSite = CallSite sysDelegateRef "CreateDelegate" False []
  (TClass sysDelegateRef) [TClass sysTypeRef, TClass sysMethodInfoRef]

threadCtorTSSite :: CallSite
threadCtorTSSite = CallSite sysThread ".ctor" True [] TVoid [TClass sysThreadStartRef]

threadCtorPTSSite :: CallSite
threadCtorPTSSite = CallSite sysThread ".ctor" True [] TVoid [TClass sysPThreadStartRef]

threadStartSite :: CallSite
threadStartSite = CallSite sysThread "Start" True [] TVoid []

threadObjStartSite :: CallSite
threadObjStartSite = CallSite sysThread "Start" True [] TVoid [TObject]

threadJoinSite :: CallSite
threadJoinSite = CallSite sysThread "Join" True [] TVoid []

threadSleepSite :: CallSite
threadSleepSite = CallSite sysThread "Sleep" False [] TVoid [TInt32]

threadCurrentSite :: CallSite
threadCurrentSite = CallSite sysThread "get_CurrentThread" False [] (TClass sysThread) []

threadIdSite :: CallSite
threadIdSite = CallSite sysThread "get_ManagedThreadId" True [] TInt32 []

monitorEnterSite, monitorExitSite :: CallSite
monitorEnterSite = CallSite sysMonitorRef "Enter" False [] TVoid [TObject]
monitorExitSite = CallSite sysMonitorRef "Exit" False [] TVoid [TObject]

monitorWaitSite :: CallSite
monitorWaitSite = CallSite sysMonitorRef "Wait" False [] TBool [TObject]

monitorPulseSite :: CallSite
monitorPulseSite = CallSite sysMonitorRef "Pulse" False [] TVoid [TObject]

monitorTryEnterSite :: CallSite
monitorTryEnterSite = CallSite sysMonitorRef "TryEnter" False [] TBool [TObject]

gcCollectSite, gcWaitSite :: CallSite
gcCollectSite = CallSite sysGCRef "Collect" False [] TVoid []
gcWaitSite = CallSite sysGCRef "WaitForPendingFinalizers" False [] TVoid []

-- | Method lookup for the current kernel's @Bench.Program@ by name:
-- @Assembly.GetExecutingAssembly().GetType("Bench.Program").GetMethod(name)@.
-- Leaves the @MethodInfo@ on the stack. Locals: @a@ (0, Assembly),
-- @t@ (1, Type).
resolveMethodInstrs :: [CilInstr]
resolveMethodInstrs =
  [ ICall asmGetExecSite, IStLoc 0
  , ILdLoc 0, ILdStr "Bench.Program", ICallVirt asmGetTypeSite, IStLoc 1
  , ILdLoc 1, ILdArg 0, ICallVirt typeGetMethodSite
  ]

-- | @SpawnTS(name)@: create and start a @ThreadStart@ thread running
-- the named static method; append it to @THS@. Locals: @a@ (0),
-- @t@ (1), @mi@ (2, MethodInfo), @dt@ (3, Type), @d@ (4, Delegate),
-- @ts@ (5, ThreadStart), @th@ (6, Thread).
spawnTSMethod :: CilMethod
spawnTSMethod =
  staticMethod "SpawnTS" TVoid [("name", TString)]
    [ CilLocal (TClass sysAssemblyRef) False, CilLocal (TClass sysTypeRef) False
    , CilLocal (TClass sysMethodInfoRef) False, CilLocal (TClass sysTypeRef) False
    , CilLocal (TClass sysDelegateRef) False, CilLocal (TClass sysThreadStartRef) False
    , CilLocal (TClass sysThread) False
    ]
    (spawnInstrsB3 resolveMethodInstrs
    [ IStLoc 2
    , ILdStr "System.Threading.ThreadStart", ICall typeGetTypeSite, IStLoc 3
    , ILdLoc 3, ILdLoc 2, ICall createDelegateSite, IStLoc 4
    , ILdLoc 4, ICastClass (TClass sysThreadStartRef), IStLoc 5
    , ILdLoc 5, INewObj threadCtorTSSite, IStLoc 6
    , ILdSFld thsSite, ILdSFld thcSite, ILdLoc 6, IStElem ElemRef
    , ILdSFld thcSite, ILdcI4 1, IAdd, IStSFld thcSite
    , ILdLoc 6, ICallVirt threadStartSite
    , IRet
    ])

spawnTSSite :: CallSite
spawnTSSite = CallSite progRef "SpawnTS" False [] TVoid [TString]

-- | @SpawnPTS(name, idx)@: create and start a
-- @ParameterizedThreadStart@ thread with a boxed @int32@ argument.
-- Locals: as @SpawnTS@ plus @arg@ (7, object).
spawnPTSMethod :: CilMethod
spawnPTSMethod =
  staticMethod "SpawnPTS" TVoid [("name", TString), ("idx", TInt32)]
    [ CilLocal (TClass sysAssemblyRef) False, CilLocal (TClass sysTypeRef) False
    , CilLocal (TClass sysMethodInfoRef) False, CilLocal (TClass sysTypeRef) False
    , CilLocal (TClass sysDelegateRef) False, CilLocal (TClass sysPThreadStartRef) False
    , CilLocal (TClass sysThread) False, CilLocal TObject False
    ]
    (spawnInstrsB3 resolveMethodInstrs
    [ IStLoc 2
    , ILdStr "System.Threading.ParameterizedThreadStart", ICall typeGetTypeSite, IStLoc 3
    , ILdLoc 3, ILdLoc 2, ICall createDelegateSite, IStLoc 4
    , ILdLoc 4, ICastClass (TClass sysPThreadStartRef), IStLoc 5
    , ILdLoc 5, INewObj threadCtorPTSSite, IStLoc 6
    , ILdSFld thsSite, ILdSFld thcSite, ILdLoc 6, IStElem ElemRef
    , ILdSFld thcSite, ILdcI4 1, IAdd, IStSFld thcSite
    , ILdArg 1, IBox TInt32, IStLoc 7
    , ILdLoc 6, ILdLoc 7, ICallVirt threadObjStartSite
    , IRet
    ])

spawnPTSSite :: CallSite
spawnPTSSite = CallSite progRef "SpawnPTS" False [] TVoid [TString, TInt32]

-- | @JoinAll()@: join every thread in @THS@. Locals: @i@ (0).
joinAllMethod :: CilMethod
joinAllMethod =
  staticMethod "JoinAll" TVoid []
    [CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "ja-loop")
    , ILdLoc 0, ILdSFld thcSite, IBge (Label "ja-done")
    , ILdSFld thsSite, ILdLoc 0, ILdElem ElemRef, ICallVirt threadJoinSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "ja-loop")
    , ILabel (Label "ja-done")
    , IRet
    ]

joinAllSite :: CallSite
joinAllSite = CallSite progRef "JoinAll" False [] TVoid []

-- | @InitThreads(n)@: allocate @THS@ with @n@ slots, reset @THC@.
initThreadsMethod :: CilMethod
initThreadsMethod =
  staticMethod "InitThreads" TVoid [("n", TInt32)]
    [CilLocal TInt32 False]
    [ ILdArg 0, INewArr threadClass, IStSFld thsSite
    , ILdcI4 0, IStSFld thcSite
    , IRet
    ]

initThreadsSite :: CallSite
initThreadsSite = CallSite progRef "InitThreads" False [] TVoid [TInt32]

-- | @InitCells(n)@: allocate @LK@\/@VL@\/@FL@ with @n@ slots, one
-- fresh lock object per slot. Locals: @i@ (0).
initCellsMethod :: CilMethod
initCellsMethod =
  staticMethod "InitCells" TVoid [("n", TInt32)]
    [CilLocal TInt32 False]
    [ ILdArg 0, INewArr TObject, IStSFld (progField "LK" (TSzArray TObject))
    , ILdArg 0, INewArr TInt32, IStSFld (progField "VL" (TSzArray TInt32))
    , ILdArg 0, INewArr TBool, IStSFld (progField "FL" (TSzArray TBool))
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "ic-loop")
    , ILdLoc 0, ILdArg 0, IBge (Label "ic-done")
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdLoc 0
    , INewObj (CallSite sysObject ".ctor" True [] TVoid []), IStElem ElemRef
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "ic-loop")
    , ILabel (Label "ic-done")
    , IRet
    ]

initCellsSite :: CallSite
initCellsSite = CallSite progRef "InitCells" False [] TVoid [TInt32]

-- | @TakeCell(idx) -> int32@: blocking MVar take. Locals: @v@ (0).
takeCellMethod :: CilMethod
takeCellMethod =
  staticMethod "TakeCell" TInt32 [("idx", TInt32)]
    [CilLocal TInt32 False]
    [ ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorEnterSite
    , ILabel (Label "tk-loop")
    , ILdSFld (progField "FL" (TSzArray TBool)), ILdArg 0, ILdElem ElemU1
    , IBrTrue (Label "tk-has")
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorWaitSite, IPop
    , IBr (Label "tk-loop")
    , ILabel (Label "tk-has")
    , ILdSFld (progField "VL" (TSzArray TInt32)), ILdArg 0, ILdElem ElemI4, IStLoc 0
    , ILdSFld (progField "FL" (TSzArray TBool)), ILdArg 0, ILdcI4 0, IStElem ElemI1
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorPulseSite
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorExitSite
    , ILdLoc 0, IRet
    ]

takeCellSite :: CallSite
takeCellSite = CallSite progRef "TakeCell" False [] TInt32 [TInt32]

-- | @PutCell(idx, v)@: blocking MVar put.
putCellMethod :: CilMethod
putCellMethod =
  staticMethod "PutCell" TVoid [("idx", TInt32), ("v", TInt32)]
    []
    [ ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorEnterSite
    , ILabel (Label "pc-loop")
    , ILdSFld (progField "FL" (TSzArray TBool)), ILdArg 0, ILdElem ElemU1
    , IBrFalse (Label "pc-free")
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorWaitSite, IPop
    , IBr (Label "pc-loop")
    , ILabel (Label "pc-free")
    , ILdSFld (progField "VL" (TSzArray TInt32)), ILdArg 0, ILdArg 1, IStElem ElemI4
    , ILdSFld (progField "FL" (TSzArray TBool)), ILdArg 0, ILdcI4 1, IStElem ElemI1
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorPulseSite
    , ILdSFld (progField "LK" (TSzArray TObject)), ILdArg 0, ILdElem ElemRef
    , ICall monitorExitSite
    , IRet
    ]

putCellSite :: CallSite
putCellSite = CallSite progRef "PutCell" False [] TVoid [TInt32, TInt32]

-- ---------------------------------------------------------------------------
-- atomic-primops-cas/default: contended CAS loop plus fetch-add.
-- ---------------------------------------------------------------------------

-- | @AtomicW()@: 5000 CAS-spin increments plus 5000 locked
-- fetch-adds on the shared @CELL@. The CAS half spins on
-- @Monitor.TryEnter@ (genuine contention misses bump the diagnostic
-- @RETR@ counter, never the oracle); the fetch-add half takes the
-- lock unconditionally. Locals: @k@ (0).
atomicWMethod :: CilMethod
atomicWMethod =
  staticMethod "AtomicW" TVoid []
    [CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "at-loop")
    , ILdLoc 0, ILdcI4 5000, IBge (Label "at-done")
    , ILabel (Label "at-cas")
    , ILdSFld (progField "CLK" TObject), ICall monitorTryEnterSite
    , IBrFalse (Label "at-miss")
    , ILdSFld (progField "CELL" TInt64), ILdcI8 1, IAdd
    , IStSFld (progField "CELL" TInt64)
    , ILdSFld (progField "CLK" TObject), ICall monitorExitSite
    , IBr (Label "at-fetch")
    , ILabel (Label "at-miss")
    , ILdSFld (progField "RETR" TInt64), ILdcI8 1, IAdd
    , IStSFld (progField "RETR" TInt64)
    , ILdcI4 0, ICall threadSleepSite
    , IBr (Label "at-cas")
    , ILabel (Label "at-fetch")
    , ILdSFld (progField "CLK" TObject), ICall monitorEnterSite
    , ILdSFld (progField "CELL" TInt64), ILdcI8 1, IAdd
    , IStSFld (progField "CELL" TInt64)
    , ILdSFld (progField "CLK" TObject), ICall monitorExitSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "at-loop")
    , ILabel (Label "at-done")
    , IRet
    ]

-- | @Run@: seed the cell, run 4 workers, return the exact total
-- @seed + 2 * workers * increments@.
atomicRunMethod :: CilMethod
atomicRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt32 False]
    [ INewObj (CallSite sysObject ".ctor" True [] TVoid []), IStSFld (progField "CLK" TObject)
    , ILdcI4 1, IConv ConvI8, IStSFld (progField "CELL" TInt64)
    , ILdcI8 0, IStSFld (progField "RETR" TInt64)
    , ILdcI4 4, ICall initThreadsSite
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "atr-spawn")
    , ILdLoc 0, ILdcI4 4, IBge (Label "atr-join")
    , ILdStr "AtomicW", ICall spawnTSSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "atr-spawn")
    , ILabel (Label "atr-join")
    , ICall joinAllSite
    , ILdSFld (progField "CELL" TInt64), IRet
    ]

atomicNative :: String
atomicNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (kernel 4 5000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "casIncr :: IORef Int -> IORef Int -> IO ()"
  , "casIncr cell racc = loop"
  , "  where"
  , "    loop = do"
  , "      old <- readIORef cell"
  , "      won <- atomicModifyIORef' cell (\\c -> if c == old then (c + 1, True) else (c, False))"
  , "      if won then pure () else modifyIORef' racc (+ 1) >> loop"
  , ""
  , "fetchAdd :: IORef Int -> IO ()"
  , "fetchAdd cell = atomicModifyIORef' cell (\\c -> (c + 1, ()))"
  , ""
  , "kernel :: Int -> Int -> Int -> IO Int64"
  , "kernel workers increments seed = do"
  , "  cell <- newIORef seed"
  , "  racc <- newIORef (0 :: Int)"
  , "  dones <- mapM (const newEmptyMVar) [1 .. workers]"
  , "  forM_ dones (\\done -> forkIO (do"
  , "    replicateM_ increments (casIncr cell racc >> fetchAdd cell)"
  , "    putMVar done ()))"
  , "  mapM_ takeMVar dones"
  , "  final <- readIORef cell"
  , "  let want = seed + 2 * workers * increments"
  , "  if final /= want then error \"atomic-primops-cas: final value mismatch\""
  , "    else pure (fromIntegral final)"
  ]

atomicKernel :: RealKernel
atomicKernel =
  mkConcKernel "atomic-primops-cas" "default" "live-atomic-cas"
    "40001\n"
    (concFieldsB3 threadFields
      [ CilField "CLK" TObject True False False
      , CilField "CELL" TInt64 True False False
      , CilField "RETR" TInt64 True False False
      ])
    [spawnTSMethod, initThreadsMethod, joinAllMethod, atomicWMethod, atomicRunMethod] []
    atomicNative

-- ---------------------------------------------------------------------------
-- mvar-pingpong/default: two workers exchanging a strict integer.
-- ---------------------------------------------------------------------------

-- | @MVarW1()@\/@MVarW2()@: 10000 take\/increment\/put hops through
-- cells 0 and 1. Locals: @k@ (0), @v@ (1).
mvarWMethod :: String -> Int32 -> Int32 -> CilMethod
mvarWMethod name takeIdx putIdx =
  staticMethod name TVoid []
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label (name ++ "-loop"))
    , ILdLoc 0, ILdcI4 10000, IBge (Label (name ++ "-done"))
    , ILdcI4 takeIdx, ICall takeCellSite, IStLoc 1
    , ILdcI4 putIdx, ILdLoc 1, ILdcI4 1, IAdd, ICall putCellSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label (name ++ "-loop"))
    , ILabel (Label (name ++ "-done"))
    , IRet
    ]

-- | @Run@: seed cell 0, run both workers, take the exact final
-- @seed + 2 * rounds@.
mvarRunMethod :: CilMethod
mvarRunMethod =
  staticMethod "Run" TInt64 []
    []
    [ ILdcI4 2, ICall initCellsSite
    , ILdcI4 2, ICall initThreadsSite
    , ILdStr "MVarW1", ICall spawnTSSite
    , ILdStr "MVarW2", ICall spawnTSSite
    , ILdcI4 0, ILdcI4 1, ICall putCellSite
    , ICall joinAllSite
    , ILdcI4 0, ICall takeCellSite, IConv ConvI8, IRet
    ]

mvarNative :: String
mvarNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (kernel 10000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "kernel :: Int -> Int -> IO Int64"
  , "kernel rounds seed = do"
  , "  a <- newEmptyMVar"
  , "  b <- newEmptyMVar"
  , "  done1 <- newEmptyMVar"
  , "  done2 <- newEmptyMVar"
  , "  _ <- forkIO (worker1 a b done1)"
  , "  _ <- forkIO (worker2 a b done2)"
  , "  putMVar a seed"
  , "  takeMVar done1"
  , "  takeMVar done2"
  , "  final <- takeMVar a"
  , "  let want = seed + 2 * rounds"
  , "  if final /= want then error \"mvar-pingpong: final value mismatch\""
  , "    else pure (fromIntegral final)"
  , "  where"
  , "    worker1 ma mb done = go rounds"
  , "      where"
  , "        go 0 = putMVar done ()"
  , "        go k = do"
  , "          v <- takeMVar ma"
  , "          putMVar mb (v + 1)"
  , "          go (k - 1)"
  , "    worker2 ma mb done = go rounds"
  , "      where"
  , "        go 0 = putMVar done ()"
  , "        go k = do"
  , "          v <- takeMVar mb"
  , "          putMVar ma (v + 1)"
  , "          go (k - 1)"
  ]

mvarKernel :: RealKernel
mvarKernel =
  mkConcKernel "mvar-pingpong" "default" "live-mvar-pingpong"
    "20001\n"
    (concFieldsB3 threadFields cellFields)
    [ spawnTSMethod, initThreadsMethod, joinAllMethod
    , initCellsMethod, takeCellMethod, putCellMethod
    , mvarWMethod "MVarW1" 0 1, mvarWMethod "MVarW2" 1 0
    , mvarRunMethod
    ] []
    mvarNative

-- ---------------------------------------------------------------------------
-- stm-contended-bank/default: lock-based STM over an account ring.
-- ---------------------------------------------------------------------------
--
-- The Day-1 surface cannot express a lock-free commit (no byref
-- atomics), so the transaction commit path is a single global
-- 'Monitor' hold with read-validate-write inside: a genuine
-- coarse-grained STM. The barrier-controlled retry\/orElse round uses
-- one blocking cell.

-- | @StmW(arg)@: 2000 transfers from account @w@ to @(w+1) mod 4@
-- under the global commit lock, spinning (yield) when the debit
-- account is empty. Locals: @w@ (0), @to@ (1), @k@ (2), @a@ (3),
-- @b@ (4).
stmWMethod :: CilMethod
stmWMethod =
  staticMethod "StmW" TVoid [("arg", TObject)]
    [ CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    ]
    [ ILdArg 0, IUnboxAny TInt32, IStLoc 0
    , ILdLoc 0, ILdcI4 1, IAdd, ILdcI4 4, IRem, IStLoc 1
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "stm-loop")
    , ILdLoc 2, ILdcI4 2000, IBge (Label "stm-done")
    , ILabel (Label "stm-tra")
    , ILdSFld (progField "CMT" TObject), ICall monitorEnterSite
    , ILdSFld (progField "ACCT" (TSzArray TInt32)), ILdLoc 0, ILdElem ElemI4, IStLoc 3
    , ILdLoc 3, ILdcI4 0, IBle (Label "stm-empty")
    , ILdSFld (progField "ACCT" (TSzArray TInt32)), ILdLoc 0
    , ILdLoc 3, ILdcI4 1, ISub, IStElem ElemI4
    , ILdSFld (progField "ACCT" (TSzArray TInt32)), ILdLoc 1, ILdElem ElemI4, IStLoc 4
    , ILdSFld (progField "ACCT" (TSzArray TInt32)), ILdLoc 1
    , ILdLoc 4, ILdcI4 1, IAdd, IStElem ElemI4
    , ILdSFld (progField "CMT" TObject), ICall monitorExitSite
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "stm-loop")
    , ILabel (Label "stm-empty")
    , ILdSFld (progField "CMT" TObject), ICall monitorExitSite
    , ILdcI4 0, ICall threadSleepSite
    , IBr (Label "stm-tra")
    , ILabel (Label "stm-done")
    , IRet
    ]

-- | @StmWaiter()@: blocks on cell 0 until the funder releases the
-- retry, recording the funded value.
stmWaiterMethod :: CilMethod
stmWaiterMethod =
  staticMethod "StmWaiter" TVoid []
    [CilLocal TInt32 False]
    [ ILdcI4 0, ICall takeCellSite, IStLoc 0
    , ILdLoc 0, IStSFld (progField "FUNDED" TInt32)
    , IRet
    ]

-- | @Run@: 4 accounts of 4000, 4 transfer workers, fund
-- conservation check, then the barrier retry\/orElse round. The
-- result is @total + seed + picked + funded@ with every check
-- folded in loudly. Locals: @i@ (0), @total@ (1, int64),
-- @picked@ (2), @funded@ (3).
stmRunMethod :: CilMethod
stmRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdcI4 4, INewArr TInt32, IStSFld (progField "ACCT" (TSzArray TInt32))
    , ILdcI4 4, ICall initThreadsSite
    , INewObj (CallSite sysObject ".ctor" True [] TVoid []), IStSFld (progField "CMT" TObject)
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "stmr-fill")
    , ILdLoc 0, ILdcI4 4, IBge (Label "stmr-spawn0")
    , ILdSFld (progField "ACCT" (TSzArray TInt32)), ILdLoc 0, ILdcI4 4000, IStElem ElemI4
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "stmr-fill")
    , ILabel (Label "stmr-spawn0")
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "stmr-spawn")
    , ILdLoc 0, ILdcI4 4, IBge (Label "stmr-join")
    , ILdStr "StmW", ILdLoc 0, ICall spawnPTSSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "stmr-spawn")
    , ILabel (Label "stmr-join")
    , ICall joinAllSite
    , ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "stmr-sum")
    , ILdLoc 0, ILdcI4 4, IBge (Label "stmr-retry")
    , ILdLoc 1, ILdSFld (progField "ACCT" (TSzArray TInt32)), ILdLoc 0
    , ILdElem ElemI4, IConv ConvI8, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "stmr-sum")
    , ILabel (Label "stmr-retry")
    -- total must be 16000; fold a loud offset otherwise.
    , ILdLoc 1, ILdcI8 16000, ICeq, IBrTrue (Label "stmr-ok1")
    , ILdLoc 1, ILdcI8 1000000000000, IAdd, IRet
    , ILabel (Label "stmr-ok1")
    -- orElse probe: empty starts at 0, so full (10) wins.
    , ILdcI4 1, ICall initCellsSite
    , ILdcI4 1, ICall initThreadsSite
    , ILdcI4 10, IStLoc 2
    , ILdStr "StmWaiter", ICall spawnTSSite
    , ILdcI4 0, ILdcI4 7, ICall putCellSite
    , ICall joinAllSite
    , ILdSFld (progField "FUNDED" TInt32), IStLoc 3
    -- funded must be 7.
    , ILdLoc 3, ILdcI4 7, ICeq, IBrTrue (Label "stmr-ok2")
    , ILdLoc 1, ILdcI8 2000000000000, IAdd, IRet
    , ILabel (Label "stmr-ok2")
    , ILdLoc 1, ILdcI4 1, IConv ConvI8, IAdd
    , ILdLoc 2, IConv ConvI8, IAdd, ILdLoc 3, IConv ConvI8, IAdd, IRet
    ]

stmNative :: String
stmNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (kernel 4 2000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "retryRound :: Int -> IO Int"
  , "retryRound seed = do"
  , "  empty <- newTVarIO (0 :: Int)"
  , "  full <- newTVarIO (10 :: Int)"
  , "  gate <- newEmptyMVar"
  , "  waiterDone <- newEmptyMVar"
  , "  funderDone <- newEmptyMVar"
  , "  _ <- forkIO (do"
  , "    v <- atomically (do"
  , "      e <- readTVar empty"
  , "      if e <= 0 then retry else pure e)"
  , "    putMVar waiterDone v)"
  , "  _ <- forkIO (do"
  , "    takeMVar gate"
  , "    atomically (writeTVar empty (7 :: Int))"
  , "    putMVar funderDone ())"
  , "  picked <- atomically"
  , "    ((readTVar empty >>= \\e -> if e > 0 then pure e else retry)"
  , "      `orElse` readTVar full)"
  , "  if picked /= 10 then error \"stm-contended-bank: orElse picked wrong account\""
  , "    else pure ()"
  , "  putMVar gate ()"
  , "  funded <- takeMVar waiterDone"
  , "  takeMVar funderDone"
  , "  if funded /= 7 then error \"stm-contended-bank: retry wake value mismatch\""
  , "    else pure (seed + picked + funded)"
  , ""
  , "kernel :: Int -> Int -> Int -> IO Int64"
  , "kernel workers transfers seed = do"
  , "  accounts <- mapM (const (newTVarIO (2 * transfers))) [1 .. workers]"
  , "  dones <- mapM (const newEmptyMVar) [1 .. workers]"
  , "  forM_ [0 .. workers - 1] (\\w -> forkIO"
  , "    (worker (accounts !! w) (accounts !! ((w + 1) `mod` workers)) (dones !! w)))"
  , "  mapM_ takeMVar dones"
  , "  balances <- mapM readTVarIO accounts"
  , "  let total = sum balances"
  , "  if total /= workers * 2 * transfers"
  , "    then error \"stm-contended-bank: funds not conserved\""
  , "    else pure ()"
  , "  if any (< 0) balances then error \"stm-contended-bank: negative balance\""
  , "    else pure ()"
  , "  extra <- retryRound seed"
  , "  pure (fromIntegral (total + extra))"
  , "  where"
  , "    worker from to done = go transfers"
  , "      where"
  , "        go 0 = putMVar done ()"
  , "        go k = do"
  , "          atomically (do"
  , "            a <- readTVar from"
  , "            if a <= 0 then retry else pure ()"
  , "            writeTVar from (a - 1)"
  , "            b <- readTVar to"
  , "            writeTVar to (b + 1))"
  , "          go (k - 1)"
  ]

stmKernel :: RealKernel
stmKernel =
  mkConcKernel "stm-contended-bank" "default" "live-stm-bank"
    "16018\n"
    (concFields3B3 threadFields cellFields
      [ CilField "ACCT" (TSzArray TInt32) True False False
      , CilField "CMT" TObject True False False
      , CilField "FUNDED" TInt32 True False False
      ])
    [ spawnTSMethod, spawnPTSMethod, initThreadsMethod, joinAllMethod
    , initCellsMethod, takeCellMethod, putCellMethod
    , stmWMethod, stmWaiterMethod, stmRunMethod
    ] []
    stmNative

-- ---------------------------------------------------------------------------
-- thread-ring/default: a token around a 32-thread Monitor ring.
-- ---------------------------------------------------------------------------

-- | @RingWorker(arg)@: unboxes its index, takes from its inbox,
-- increments, puts to its outbox; propagates the stop sentinel and
-- records the first terminal value. Locals: @i@ (0), @in@ (1),
-- @out@ (2), @v@ (3).
ringWorkerMethod :: CilMethod
ringWorkerMethod =
  staticMethod "RingWorker" TVoid [("arg", TObject)]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 0, IUnboxAny TInt32, IStLoc 0
    , ILdLoc 0, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, ILdcI4 32, IRem, IStLoc 2
    , ILabel (Label "rg-loop")
    , ILdLoc 1, ICall takeCellSite, IStLoc 3
    , ILdLoc 3, ILdcI4 0, IClt, IBrFalse (Label "rg-live")
    , ILdLoc 2, ILdcI4 (-1), ICall putCellSite
    , IRet
    , ILabel (Label "rg-live")
    , ILdLoc 3, ILdcI4 20001, IClt, IBrTrue (Label "rg-next")
    , ILdSFld (progField "RSL" TObject), ICall monitorEnterSite
    , ILdSFld (progField "RSET" TBool), IBrTrue (Label "rg-set")
    , ILdLoc 3, IStSFld (progField "RES" TInt32)
    , ILdcI4 1, IStSFld (progField "RSET" TBool)
    , ILabel (Label "rg-set")
    , ILdSFld (progField "RSL" TObject), ICall monitorExitSite
    , ILdLoc 2, ILdcI4 (-1), ICall putCellSite
    , IRet
    , ILabel (Label "rg-next")
    , ILdLoc 2, ILdLoc 3, ILdcI4 1, IAdd, ICall putCellSite
    , IBr (Label "rg-loop")
    ]

-- | @Run@: 32 cells, 32 workers, seed the ring, join, return the
-- terminal value (@seed + hops@). Locals: @i@ (0).
ringRunMethod :: CilMethod
ringRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt32 False]
    [ ILdcI4 32, ICall initCellsSite
    , ILdcI4 32, ICall initThreadsSite
    , INewObj (CallSite sysObject ".ctor" True [] TVoid []), IStSFld (progField "RSL" TObject)
    , ILdcI4 0, IStSFld (progField "RSET" TBool)
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "rgr-spawn")
    , ILdLoc 0, ILdcI4 32, IBge (Label "rgr-seed")
    , ILdStr "RingWorker", ILdLoc 0, ICall spawnPTSSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "rgr-spawn")
    , ILabel (Label "rgr-seed")
    , ILdcI4 0, ILdcI4 1, ICall putCellSite
    , ICall joinAllSite
    , ILdSFld (progField "RES" TInt32), IConv ConvI8, IRet
    ]

ringNative :: String
ringNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (kernel 32 20000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "kernel :: Int -> Int -> Int -> IO Int64"
  , "kernel threads hops seed = do"
  , "  ring <- mapM (const newEmptyMVar) [1 .. threads]"
  , "  dones <- mapM (const newEmptyMVar) [1 .. threads]"
  , "  result <- newEmptyMVar"
  , "  let at i = ring !! (i `mod` threads)"
  , "  forM_ [0 .. threads - 1] (\\i ->"
  , "    forkIO (worker result (at i) (at (i + 1)) (dones !! i)))"
  , "  putMVar (head ring) (Just seed)"
  , "  mapM_ takeMVar dones"
  , "  final <- takeMVar result"
  , "  let want = seed + hops"
  , "  if final /= want then error \"thread-ring: final counter mismatch\""
  , "    else pure (fromIntegral final)"
  , "  where"
  , "    target = seed + hops"
  , "    worker res inbox outbox done = loop"
  , "      where"
  , "        loop = do"
  , "          mv <- takeMVar inbox"
  , "          case mv of"
  , "            Nothing -> putMVar outbox Nothing >> putMVar done ()"
  , "            Just v"
  , "              | v >= target -> do"
  , "                  _ <- tryPutMVar res v"
  , "                  putMVar outbox Nothing"
  , "                  putMVar done ()"
  , "              | otherwise -> putMVar outbox (Just (v + 1)) >> loop"
  ]

ringKernel :: RealKernel
ringKernel =
  mkConcKernel "thread-ring" "default" "live-thread-ring"
    "20001\n"
    (concFields3B3 threadFields cellFields
      [ CilField "RSL" TObject True False False
      , CilField "RES" TInt32 True False False
      , CilField "RSET" TBool True False False
      ])
    [ spawnPTSMethod, initThreadsMethod, joinAllMethod
    , initCellsMethod, takeCellMethod, putCellMethod
    , ringWorkerMethod, ringRunMethod
    ] []
    ringNative

-- ---------------------------------------------------------------------------
-- thread-enumerate/default: registry scan over live workers.
-- ---------------------------------------------------------------------------
--
-- The CLR has no managed-thread enumeration API, so the kernel keeps
-- its own barrier-held worker registry (one @ManagedThreadId@ per
-- slot under a 'Monitor' hold, mirroring the suite's owned-worker
-- list) and repeatedly scans it, verifying membership of every owned
-- worker exactly as the suite verifies @listThreads@ membership.

-- | @EnumWorker(arg)@: register, signal readiness, wait on a
-- single end-barrier on its dedicated cell, exit. Locals: @i@ (0),
-- @th@ (1, Thread), @tid@ (2). Each worker owns exactly one cell
-- (@idx@): the main thread releases every cell after the scan, so
-- the main thread never blocks on a worker and no two workers ever
-- share a lock.
enumWorkerMethod :: CilMethod
enumWorkerMethod =
  staticMethod "EnumWorker" TVoid [("arg", TObject)]
    [CilLocal TInt32 False, CilLocal threadClass False, CilLocal TInt32 False]
    [ ILdArg 0, IUnboxAny TInt32, IStLoc 0
    , ICall threadCurrentSite, IStLoc 1
    , ILdLoc 1, ICallVirt threadIdSite, IStLoc 2
    , ILdSFld (progField "REG" (TSzArray TInt32)), ILdLoc 0
    , ILdLoc 2, IStElem ElemI4
    , ILdSFld (progField "RDL" TObject), ICall monitorEnterSite
    , ILdSFld (progField "RDC" TInt32), ILdcI4 1, IAdd
    , IStSFld (progField "RDC" TInt32)
    , ILdSFld (progField "RDL" TObject), ICall monitorExitSite
    , ILdLoc 0, ICall takeCellSite, IPop
    , IRet
    ]

-- | @Run@: spawn 32 workers on dedicated cells, scan the registry
-- 2000 times verifying all 32 memberships per scan, release every
-- cell once, and join. Workers block only on the main thread (each
-- on its own cell, released after the scan); the main thread never
-- blocks on a worker, so the barrier cannot deadlock. The result is
-- @seed + enumerations * workers@ with every check folded in
-- loudly. Locals: @i@ (0), @k@ (1), @total@ (2, int64), @s@ (3).
enumRunMethod :: CilMethod
enumRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdcI4 32, ICall initCellsSite
    , ILdcI4 32, ICall initThreadsSite
    , ILdcI4 32, INewArr TInt32, IStSFld (progField "REG" (TSzArray TInt32))
    , ILdcI4 0, IStSFld (progField "RDC" TInt32)
    , INewObj (CallSite sysObject ".ctor" True [] TVoid []), IStSFld (progField "RDL" TObject)
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "enr-spawn")
    , ILdLoc 0, ILdcI4 32, IBge (Label "enr-ready")
    , ILdStr "EnumWorker", ILdLoc 0, ICall spawnPTSSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "enr-spawn")
    , ILabel (Label "enr-ready")
    , ILdSFld (progField "RDC" TInt32), ILdcI4 32, ICeq, IBrTrue (Label "enr-owned")
    , ILdcI4 0, ICall threadSleepSite
    , IBr (Label "enr-ready")
    , ILabel (Label "enr-owned")
    -- owned check: every slot nonzero.
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "enr-check")
    , ILdLoc 0, ILdcI4 32, IBge (Label "enr-go")
    , ILdSFld (progField "REG" (TSzArray TInt32)), ILdLoc 0, ILdElem ElemI4
    , ILdcI4 0, ICeq, IBrFalse (Label "enr-checknext")
    , ILdcI8 (-7000000000000), IRet
    , ILabel (Label "enr-checknext")
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "enr-check")
    , ILabel (Label "enr-go")
    -- No pre-scan barrier: workers already wait on their dedicated
    -- cells (empty until the release below), so the scan observes
    -- the stable registered set while every worker stays alive.
    , ILabel (Label "enr-scan")
    , ILdcI8 0, IStLoc 2
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "enr-outer")
    , ILdLoc 1, ILdcI4 2000, IBge (Label "enr-stop")
    , ILdcI4 0, IStLoc 3
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "enr-inner")
    , ILdLoc 0, ILdcI4 32, IBge (Label "enr-innerdone")
    , ILdSFld (progField "REG" (TSzArray TInt32)), ILdLoc 0, ILdElem ElemI4
    , ILdcI4 0, ICeq, IBrFalse (Label "enr-miss")
    , ILdLoc 3, ILdcI4 1, ISub, IStLoc 3
    , IBr (Label "enr-innernext")
    , ILabel (Label "enr-miss")
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , ILabel (Label "enr-innernext")
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "enr-inner")
    , ILabel (Label "enr-innerdone")
    -- inner count must be 32; fold loudly otherwise.
    , ILdLoc 3, ILdcI4 32, ICeq, IBrTrue (Label "enr-countok")
    , ILdLoc 2, ILdcI8 3000000000000, IAdd, IStLoc 2
    , ILabel (Label "enr-countok")
    , ILdLoc 2, ILdLoc 3, IConv ConvI8, IAdd, IStLoc 2
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "enr-outer")
    , ILabel (Label "enr-stop")
    -- Release: exactly one put per dedicated cell. Every cell starts
    -- empty and takes exactly one signal, so no put can block and no
    -- two threads ever contend on one lock.
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "enr-relloop")
    , ILdLoc 0, ILdcI4 32, IBge (Label "enr-join")
    , ILdLoc 0, ILdcI4 1, ICall putCellSite
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "enr-relloop")
    , ILabel (Label "enr-join")
    , ICall joinAllSite
    , ILdLoc 2, ILdcI4 1, IConv ConvI8, IAdd, IRet
    ]

enumNative :: String
enumNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (kernel 32 2000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "kernel :: Int -> Int -> Int -> IO Int64"
  , "kernel workers enumerations seed = do"
  , "  go <- newEmptyMVar"
  , "  stop <- newEmptyMVar"
  , "  done <- newEmptyMVar"
  , "  readyCount <- newMVar (0 :: Int)"
  , "  ownedBox <- newMVar []"
  , "  let worker = do"
  , "        tid <- myThreadId"
  , "        modifyMVar_ ownedBox (\\ts -> pure (tid : ts))"
  , "        modifyMVar_ readyCount (\\c -> pure (c + 1))"
  , "        takeMVar go"
  , "        takeMVar stop"
  , "        putMVar done ()"
  , "  replicateM_ workers (forkIO worker)"
  , "  waitFor readyCount workers"
  , "  owned <- readMVar ownedBox"
  , "  replicateM_ workers (putMVar go ())"
  , "  total <- enumerate enumerations owned 0"
  , "  replicateM_ workers (putMVar stop ())"
  , "  replicateM_ workers (takeMVar done)"
  , "  pure (fromIntegral (seed + total))"
  , "  where"
  , "    waitFor ref n = do"
  , "      c <- readMVar ref"
  , "      if c < n then yield >> waitFor ref n else pure ()"
  , "    enumerate 0 _ acc = pure acc"
  , "    enumerate k owned acc = do"
  , "      live <- listThreads"
  , "      _ <- evaluate (length live)"
  , "      let found = length (filter (`elem` live) owned)"
  , "      if found /= workers"
  , "        then error \"thread-enumerate: owned worker missing from listThreads\""
  , "        else enumerate (k - 1) owned (acc + found)"
  ]

enumKernel :: RealKernel
enumKernel =
  mkConcKernel "thread-enumerate" "default" "live-thread-enumerate"
    "64001\n"
    (concFields3B3 threadFields cellFields
      [ CilField "REG" (TSzArray TInt32) True False False
      , CilField "RDC" TInt32 True False False
      , CilField "RDL" TObject True False False
      ])
    [ spawnPTSMethod, initThreadsMethod, joinAllMethod
    , initCellsMethod, takeCellMethod, putCellMethod
    , enumWorkerMethod, enumRunMethod
    ] []
    enumNative

-- ---------------------------------------------------------------------------
-- exception-catch-unwind/async: throwTo between live threads.
-- ---------------------------------------------------------------------------
--
-- CIL has no SEH, so delivery is explicit: the main thread raises a
-- pending-exception flag under the delivery lock (the @throwTo@
-- moment) and releases the worker from its barrier wait; the worker
-- observes the flag at its safe point, records delivery, and exits.
-- 2000 rounds in one 'Run'; the total is @seed + rounds@
-- deterministically.

-- | @AsyncW()@: signal readiness, block on the ack cell, observe the
-- pending flag, record delivery.
asyncWMethod :: CilMethod
asyncWMethod =
  staticMethod "AsyncW" TVoid []
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdcI4 0, ILdcI4 1, ICall putCellSite
    , ILdcI4 1, ICall takeCellSite, IStLoc 0
    , ILdSFld (progField "PEXL" TObject), ICall monitorEnterSite
    , ILdSFld (progField "PEX" TBool), IStLoc 1
    , ILdSFld (progField "PEXL" TObject), ICall monitorExitSite
    , ILdLoc 1, IBrFalse (Label "asw-miss")
    , ILdcI4 1, IStSFld (progField "DONEV" TInt32)
    , IRet
    , ILabel (Label "asw-miss")
    , ILdcI4 0, IStSFld (progField "DONEV" TInt32)
    , IRet
    ]

-- | @Run@: 2000 masked-setup\/throwTo\/join rounds. Locals: @r@
-- (0), @total@ (1, int64).
asyncRunMethod :: CilMethod
asyncRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt32 False, CilLocal TInt64 False]
    [ INewObj (CallSite sysObject ".ctor" True [] TVoid []), IStSFld (progField "PEXL" TObject)
    , ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "asr-loop")
    , ILdLoc 0, ILdcI4 2000, IBge (Label "asr-done")
    , ILdcI4 0, IStSFld (progField "PEX" TBool)
    , ILdcI4 2, ICall initCellsSite
    , ILdcI4 1, ICall initThreadsSite
    , ILdStr "AsyncW", ICall spawnTSSite
    -- ready barrier: the masked-setup handshake.
    , ILdcI4 0, ICall takeCellSite, IPop
    -- throwTo: raise under the delivery lock, then release.
    , ILdSFld (progField "PEXL" TObject), ICall monitorEnterSite
    , ILdcI4 1, IStSFld (progField "PEX" TBool)
    , ILdSFld (progField "PEXL" TObject), ICall monitorExitSite
    , ILdcI4 1, ILdcI4 1, ICall putCellSite
    , ICall joinAllSite
    , ILdLoc 1, ILdSFld (progField "DONEV" TInt32), IConv ConvI8, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "asr-loop")
    , ILabel (Label "asr-done")
    -- total must be 2000; fold loudly otherwise.
    , ILdLoc 1, ILdcI8 2000, ICeq, IBrTrue (Label "asr-ok")
    , ILdLoc 1, ILdcI8 1000000000000, IAdd, IRet
    , ILabel (Label "asr-ok")
    , ILdLoc 1, ILdcI4 1, IConv ConvI8, IAdd, IRet
    ]

asyncNative :: String
asyncNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (go 2000 0)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "asyncRound :: IO Int"
  , "asyncRound = mask (\\restore -> do"
  , "  ready <- newEmptyMVar"
  , "  ack <- newEmptyMVar"
  , "  done <- newEmptyMVar"
  , "  tidBox <- newEmptyMVar"
  , "  _ <- forkIO (do"
  , "    putMVar tidBox =<< myThreadId"
  , "    putMVar ready ()"
  , "    r <- try (restore (takeMVar ack) >> pure (0 :: Int)) :: IO (Either SomeException Int)"
  , "    case r of"
  , "      Left e"
  , "        | Just (_ :: AsyncException) <- fromException e -> putMVar done (1 :: Int)"
  , "        | otherwise -> throwIO e"
  , "      Right _ -> putMVar done (0 :: Int))"
  , "  takeMVar ready"
  , "  tid <- takeMVar tidBox"
  , "  throwTo tid UserInterrupt"
  , "  putMVar ack ()"
  , "  takeMVar done)"
  , ""
  , "go :: Int -> Int64 -> IO Int64"
  , "go 0 acc = pure (1 + acc)"
  , "go k acc = do"
  , "  v <- asyncRound"
  , "  go (k - 1) (acc + fromIntegral v)"
  ]

excAsyncKernel :: RealKernel
excAsyncKernel =
  mkConcKernel "exception-catch-unwind" "async" "live-exception-async"
    "2001\n"
    (concFields3B3 threadFields cellFields
      [ CilField "PEX" TBool True False False
      , CilField "PEXL" TObject True False False
      , CilField "DONEV" TInt32 True False False
      ])
    [ spawnTSMethod, initThreadsMethod, joinAllMethod
    , initCellsMethod, takeCellMethod, putCellMethod
    , asyncWMethod, asyncRunMethod
    ] []
    asyncNative

-- ---------------------------------------------------------------------------
-- exception-catch-unwind/cancel-O0: spin-poll cancellation.
-- ---------------------------------------------------------------------------
--
-- The non-allocating-loop cancellation subvariant: the worker spins on
-- a volatile stop flag (one safe-point poll per iteration, mirroring
-- the unoptimized spin with a bounded watchdog), the main thread
-- signals it and joins through the done ack. 2000 rounds in one
-- 'Run'; the total is @seed + rounds@ deterministically.

-- | @CancelW()@: spin until @STOPS@ is set, then set @DONEC@.
cancelWMethod :: CilMethod
cancelWMethod =
  staticMethod "CancelW" TVoid []
    []
    [ ILabel (Label "cnw-loop")
    , IVolatile (ILdSFld (progField "STOPS" TInt32)), ILdcI4 0, ICeq
    , IBrTrue (Label "cnw-loop")
    , ILdcI4 1, IVolatile (IStSFld (progField "DONEC" TInt32))
    , IRet
    ]

-- | @Run@: 2000 signal\/ack rounds with a bounded watchdog spin in
-- the main thread. Locals: @r@ (0), @total@ (1, int64), @spin@ (2).
cancelRunMethod :: CilMethod
cancelRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "cnr-loop")
    , ILdLoc 0, ILdcI4 2000, IBge (Label "cnr-done")
    , ILdcI4 0, IStSFld (progField "STOPS" TInt32)
    , ILdcI4 0, IStSFld (progField "DONEC" TInt32)
    , ILdcI4 1, ICall initThreadsSite
    , ILdStr "CancelW", ICall spawnTSSite
    -- Signal the stop (the watchdog always finds the ack: the worker
    -- polls every iteration).
    , ILdcI4 1, IStSFld (progField "STOPS" TInt32)
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "cnr-watch")
    , IVolatile (ILdSFld (progField "DONEC" TInt32)), ILdcI4 0, ICeq
    , IBrFalse (Label "cnr-joined")
    , ILdLoc 2, ILdcI4 2000000000, ICeq, IBrTrue (Label "cnr-joined")
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "cnr-watch")
    , ILabel (Label "cnr-joined")
    , ICall joinAllSite
    , ILdLoc 1, IVolatile (ILdSFld (progField "DONEC" TInt32)), IConv ConvI8, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "cnr-loop")
    , ILabel (Label "cnr-done")
    -- total must be 2000; fold loudly otherwise.
    , ILdLoc 1, ILdcI8 2000, ICeq, IBrTrue (Label "cnr-ok")
    , ILdLoc 1, ILdcI8 1000000000000, IAdd, IRet
    , ILabel (Label "cnr-ok")
    , ILdLoc 1, ILdcI4 1, IConv ConvI8, IAdd, IRet
    ]

cancelNative :: String
cancelNative = unlines
  [ "run :: Int64"
  , "run = unsafePerformIO (go 2000 0)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "cancelRound :: IO Int"
  , "cancelRound = do"
  , "  stop <- newEmptyMVar"
  , "  done <- newEmptyMVar"
  , "  _ <- forkIO (spin stop done)"
  , "  putMVar stop ()"
  , "  r <- timeout 5000000 (takeMVar done)"
  , "  case r of"
  , "    Nothing -> error \"exception-catch-unwind: watchdog expired\""
  , "    Just _ -> pure 1"
  , "  where"
  , "    spin stop done = loop"
  , "      where"
  , "        loop = do"
  , "          hit <- tryTakeMVar stop"
  , "          case hit of"
  , "            Just _ -> putMVar done ()"
  , "            Nothing -> loop"
  , ""
  , "go :: Int -> Int64 -> IO Int64"
  , "go 0 acc = pure (1 + acc)"
  , "go k acc = do"
  , "  v <- cancelRound"
  , "  go (k - 1) (acc + fromIntegral v)"
  ]

excCancelKernel :: RealKernel
excCancelKernel =
  mkConcKernel "exception-catch-unwind" "cancel-O0" "live-exception-cancel"
    "2001\n"
    (concFieldsB3 threadFields
      [ CilField "STOPS" TInt32 True False False
      , CilField "DONEC" TInt32 True False False
      ])
    [spawnTSMethod, initThreadsMethod, joinAllMethod, cancelWMethod, cancelRunMethod] []
    cancelNative

-- ---------------------------------------------------------------------------
-- ffi-downcall-upcall/safe-downcall: managed-wrapper downcall loop.
-- ---------------------------------------------------------------------------
--
-- The same @bench_transform@ leaf as the unsafe cell, reached through
-- a separately compiled managed wrapper method (the suite's safe path
-- goes through the RTS capability-release transition; the Day-1
-- writer always emits the same P\/Invoke transition flags, so the
-- measured difference is the extra managed frame plus the full
-- transition).

-- | Local call site into the kernel's own @Bench.Program@ type.
tier3LocalSite :: String -> CilType -> [CilType] -> CallSite
tier3LocalSite m ret params = CallSite progRef m False [] ret params

safeTransformMethod :: CilMethod
safeTransformMethod =
  CilMethod
    "bench_transform"
    TInt32
    [("x", TInt32)]
    True
    True
    False
    True
    []
    Nothing
    []
    (Just (CilPInvoke "ffi_helper" "bench_transform" pinvokeFlagsCdecl))
    False

safeTransformSite :: CallSite
safeTransformSite = CallSite progRef "bench_transform" False [] TInt32 [TInt32]

-- | @SafeX(x)@: the managed wrapper around the safe leaf.
safeWrapMethod :: CilMethod
safeWrapMethod =
  staticMethod "SafeX" TInt32 [("x", TInt32)] []
    [ ILdArg 0, ICall safeTransformSite, IRet
    ]

safeWrapSite :: CallSite
safeWrapSite = tier3LocalSite "SafeX" TInt32 [TInt32]

-- | @Run() -> int64@: 10000 wrapper-mediated downcalls, @arg = seed
-- + i@ (@int32@, seed 1), unsigned result zero-extended into the sum.
-- Locals: @acc@ (0, int64), @i@ (1, int32).
safeRunMethod :: CilMethod
safeRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt64 False
  , CilLocal TInt32 False
  ]
  [ ILdcI8 0, IStLoc 0
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "sfe-loop")
  , ILdLoc 1, ILdcI4 10000, IBge (Label "sfe-done")
  , ILdcI4 1, ILdLoc 1, IAdd
  , ICall safeWrapSite
  , IConv ConvU8
  , ILdLoc 0, IAdd, IStLoc 0
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "sfe-loop")
  , ILabel (Label "sfe-done")
  , ILdLoc 0, IRet
  ]

safePrintOracleMethod :: CilMethod
safePrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ILdcI8 21475644948600, ICall writeI64Site, IRet]

safeKernelCode :: String
safeKernelCode = unlines
  [ "foreign import ccall safe \"bench_transform\" benchTransformSafe :: Word32 -> Word32"
  , ""
  , "ffiCalls :: Int"
  , "ffiCalls = 10000"
  , ""
  , "ffiSeed :: Int"
  , "ffiSeed = 1"
  , ""
  , "ffiGo :: Int -> Int64 -> Int64"
  , "ffiGo i acc"
  , "  | i >= ffiCalls = acc"
  , "  | otherwise = ffiGo (i + 1) (acc + fromIntegral (benchTransformSafe arg))"
  , "  where"
  , "    arg :: Word32"
  , "    arg = fromIntegral (ffiSeed + i)"
  , ""
  , "run :: Int64"
  , "run = ffiGo 0 0"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

safeProgram :: CilTypeDef
safeProgram = CilTypeDef "Bench" "Program" True True True sysObject []
  [safeRunMethod, safePrintOracleMethod, safeWrapMethod, safeTransformMethod]

ffiSafeKernel :: RealKernel
ffiSafeKernel =
  let prog = safeProgram
      asm = mkTimedAssembly "live-ffi-safe-downcall" prog []
  in RealKernel
      { rkBenchmark = "ffi-downcall-upcall"
      , rkVariant = "safe-downcall"
      , rkApp = "live-ffi-safe-downcall"
      , rkProgram = prog
      , rkExtraTypes = []
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource safeKernelCode
      , rkExpectedStdout = "21475644948600\n"
      }

-- ---------------------------------------------------------------------------
-- ffi-downcall-upcall/callback: genuine reverse-P/Invoke callback.
-- ---------------------------------------------------------------------------
--
-- The static @Cb32@ callback (@x * 3 + 7@) is wrapped once in the
-- non-generic @Bench.CbDel@ @MulticastDelegate@ subclass and invoked
-- on every one of 10000 rounds through the real @bench_call_cb@
-- P\/Invoke leaf, folding every result into the sum. A plain
-- @ldftn@-of-@UnmanagedCallersOnly@ @Cb@ with an explicit
-- @CallConvCdecl@ was attempted first and the emitted dll threw
-- @InvalidProgramException@ iff the @ldftn@ was present; that
-- bisection predates the writer's @ldftn@ opcode fix (@0xFE 0x35@ was
-- emitted, ECMA-335 III mandates @0xFE 0x06@), so the UCO route was
-- not re-probed. The ECMA-335 delegate is the natively marshaled
-- construct (no extra assembly references), so a genuine native leg
-- is emitted. Folded values are byte-identical to the native-upcall
-- oracle (@150085000@).

-- | The non-generic delegate type: @Bench.CbDel@ extends
-- @[System.Runtime]System.MulticastDelegate@ (@Public | Sealed@).
cbDelRef :: CilTypeRef
cbDelRef = CilTypeRef Nothing "Bench" "CbDel"

-- | @[System.Runtime]System.MulticastDelegate@: the delegate base
-- (type-forwarded at load like the other core types).
multicastDelegateRef :: CilTypeRef
multicastDelegateRef = net10Ref "System.Runtime" "System" "MulticastDelegate"

-- | Runtime @.ctor(object, native int) -> void@ (@Public | HideBySig |
-- SpecialName | RTSpecialName = 0x1886@, @ImplFlags = runtime@): the
-- writer emits @RVA = 0@ and no body ('CilDllWriter.isRuntimeManaged').
cbDelCtorMethod :: CilMethod
cbDelCtorMethod =
  CilMethod
    ".ctor"
    TVoid
    [("target", TObject), ("method", TNativeInt)]
    False
    True
    False
    True
    []
    Nothing
    []
    Nothing
    False

-- | Runtime @Invoke(int32) -> int32@ (@Public | HideBySig | NewSlot |
-- Virtual = 0x01C6@, @ImplFlags = runtime@): the managed signature the
-- P\/Invoke marshaler calls per round (@uint32@ is 'TInt32' with the
-- unsigned CIL operators, as for every other Day-1 leaf).
cbDelInvokeMethod :: CilMethod
cbDelInvokeMethod =
  CilMethod
    "Invoke"
    TInt32
    [("x", TInt32)]
    False
    True
    True
    True
    []
    Nothing
    []
    Nothing
    False

-- | The delegate type definition (an extra kernel type: the program
-- type is abstract sealed and cannot be instantiated).
cbDelType :: CilTypeDef
cbDelType = CilTypeDef "Bench" "CbDel" True True False multicastDelegateRef
  []
  [cbDelCtorMethod, cbDelInvokeMethod]

-- | Call site for the managed callback wrapped by the delegate:
-- @ldftn@ of a plain static method needs no @UnmanagedCallersOnly@
-- attribute (the delegate, not a raw function pointer, crosses the
-- P\/Invoke boundary).
cb32Site :: CallSite
cb32Site = CallSite progRef "Cb32" False [] TInt32 [TInt32]

-- | @Cb(x) = x * 3 + 7@ (@int32@ arithmetic, matching the suite's
-- @Word32@ @haskellFn@ over the benchmark range where no wrap occurs).
cb32Method :: CilMethod
cb32Method =
  staticMethod "Cb32" TInt32 [("x", TInt32)] []
    [ ILdArg 0, ILdcI4 3, IMul, ILdcI4 7, IAdd, IRet
    ]

-- | Real P\/Invoke leaf: @bench_call_cb(class Bench.CbDel, int32) ->
-- int32@, static, non-virtual, empty body, no locals.
benchCallCbMethod :: CilMethod
benchCallCbMethod =
  CilMethod
    "bench_call_cb"
    TInt32
    [("f", TClass cbDelRef), ("x", TInt32)]
    True
    True
    False
    True
    []
    Nothing
    []
    (Just (CilPInvoke "ffi_helper" "bench_call_cb" pinvokeFlagsCdecl))
    False

-- | Call site for the real P\/Invoke leaf.
benchCallCbSite :: CallSite
benchCallCbSite =
  CallSite progRef "bench_call_cb" False [] TInt32 [TClass cbDelRef, TInt32]

-- | Constructor call site of the delegate type.
cbDelCtorSite :: CallSite
cbDelCtorSite =
  CallSite cbDelRef ".ctor" True [] TVoid [TObject, TNativeInt]

-- | @Run() -> int64@: instantiate @Bench.CbDel@ around @Cb32@ once
-- (@ldnull@ + @ldftn@ + @newobj@), then 10000 real @bench_call_cb@
-- rounds (@x = seed + i@ with @seed = 1@), zero-extending each
-- @uint32@ result into the 'Int64' sum. Locals: @acc@ (0, int64),
-- @i@ (1, int32), @cb@ (2, the delegate, reloaded after the loop so
-- the GC keeps it alive across the campaign).
callbackRunMethod :: CilMethod
callbackRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal TInt64 False
    , CilLocal TInt32 False
    , CilLocal (TClass cbDelRef) False
    ]
    [ ILdcI8 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILdNull, ILdftn cb32Site, INewObj cbDelCtorSite, IStLoc 2
    , ILabel (Label "cbb-loop")
    , ILdLoc 1, ILdcI4 10000, IBge (Label "cbb-done")
    , ILdLoc 2
    , ILdLoc 1, ILdcI4 1, IAdd
    , ICall benchCallCbSite
    , IConv ConvU8
    , ILdLoc 0, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "cbb-loop")
    , ILabel (Label "cbb-done")
    , ILdLoc 2, IPop
    , ILdLoc 0, IRet
    ]

callbackPrintOracleMethod :: CilMethod
callbackPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ILdcI8 150085000, ICall writeI64Site, IRet]

callbackKernelCode :: String
callbackKernelCode = unlines
  [ "foreign import ccall \"wrapper\" mkCallback :: (Word32 -> IO Word32) -> IO (FunPtr (Word32 -> IO Word32))"
  , "foreign import ccall \"bench_call_cb\" c_callCb :: FunPtr (Word32 -> IO Word32) -> Word32 -> IO Word32"
  , ""
  , "haskellFn :: Word32 -> IO Word32"
  , "haskellFn x = evaluate (x * 3 + 7)"
  , ""
  , "ffiCalls :: Int"
  , "ffiCalls = 10000"
  , ""
  , "ffiSeed :: Int"
  , "ffiSeed = 1"
  , ""
  , "goCallback :: FunPtr (Word32 -> IO Word32) -> Int -> Int -> IO Int64"
  , "goCallback cb calls seed = go 0 0"
  , "  where"
  , "    go acc i"
  , "      | i >= calls = pure acc"
  , "      | otherwise = do"
  , "          v <- c_callCb cb (fromIntegral (seed + i))"
  , "          go (acc + fromIntegral v) (i + 1)"
  , ""
  , "run :: Int64"
  , "run = unsafePerformIO (do"
  , "  cb <- mkCallback haskellFn"
  , "  goCallback cb ffiCalls ffiSeed)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

callbackProgram :: CilTypeDef
callbackProgram = CilTypeDef "Bench" "Program" True True True sysObject
  []
  [callbackRunMethod, callbackPrintOracleMethod, cb32Method, benchCallCbMethod]

ffiCallbackKernel :: RealKernel
ffiCallbackKernel =
  let prog = callbackProgram
      asm = mkTimedAssembly "live-ffi-callback" prog [cbDelType]
  in RealKernel
      { rkBenchmark = "ffi-downcall-upcall"
      , rkVariant = "callback"
      , rkApp = "live-ffi-callback"
      , rkProgram = prog
      , rkExtraTypes = [cbDelType]
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource callbackKernelCode
      , rkExpectedStdout = "150085000\n"
      }

-- ---------------------------------------------------------------------------
-- ffi-downcall-upcall/foreignptr-finalize: exactly-once cleanup.
-- ---------------------------------------------------------------------------
--
-- @Bench.FpHandle@ is a plain finalizable class whose @Finalize@
-- override bumps the static @FPC@ counter. Each 'Run' performs the
-- 10000 downcalls, allocates one handle inside a helper (so the
-- reference is dead on return), forces @GC.Collect@ plus
-- @WaitForPendingFinalizers@, and folds the counter in: the result
-- is @downSum + seed + 1@, loudly corrupted when the finalizer did
-- not run exactly once --- the managed mirror of the suite's
-- @finalizeForeignPtr@ exactly-once gate.

-- | The finalizable handle type (extra type, not @Bench.Program@:
-- the program type is abstract sealed and cannot be instantiated).
fpHandleRef :: CilTypeRef
fpHandleRef = CilTypeRef Nothing "Bench" "FpHandle"

fpCountSite :: FieldRefSite
fpCountSite = FieldRefSite fpHandleRef "FPC" TInt32

fpHandleType :: CilTypeDef
fpHandleType = CilTypeDef "Bench" "FpHandle" True False False sysObject
  [CilField "FPC" TInt32 True True False]
  [ CilMethod ".ctor" TVoid [] False True False True [] Nothing
      [ ILdArg 0
      , ICall (CallSite sysObject ".ctor" True [] TVoid [])
      , IRet
      ]
      Nothing False
  , CilMethod "Finalize" TVoid [] False True True True [] Nothing
      [ ILdSFld fpCountSite, ILdcI4 1, IAdd, IStSFld fpCountSite
      , IRet
      ]
      Nothing False
  ]

fpAllocMethod :: CilMethod
fpAllocMethod =
  staticMethod "FpAllocOne" TVoid []
    []
    [ INewObj (CallSite fpHandleRef ".ctor" True [] TVoid []), IPop
    , IRet
    ]

foreignPInvokeMethod :: CilMethod
foreignPInvokeMethod =
  CilMethod
    "bench_transform"
    TInt32
    [("x", TInt32)]
    True
    True
    False
    True
    []
    Nothing
    []
    (Just (CilPInvoke "ffi_helper" "bench_transform" pinvokeFlagsCdecl))
    False

foreignPInvokeSite :: CallSite
foreignPInvokeSite = CallSite progRef "bench_transform" False [] TInt32 [TInt32]

-- | @Run() -> int64@: 10000 downcalls, one finalized handle,
-- exactly-once counter folded in.
-- Locals: @acc@ (0, int64), @i@ (1, int32), @fc@ (2).
foreignRunMethod :: CilMethod
foreignRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt64 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdcI8 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "fpf-loop")
    , ILdLoc 1, ILdcI4 10000, IBge (Label "fpf-gc")
    , ILdcI4 1, ILdLoc 1, IAdd
    , ICall foreignPInvokeSite
    , IConv ConvU8
    , ILdLoc 0, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "fpf-loop")
    , ILabel (Label "fpf-gc")
    , ICall (tier3LocalSite "FpAllocOne" TVoid [])
    , ICall gcCollectSite
    , ICall gcWaitSite
    , ILdSFld fpCountSite, IStLoc 2
    , ILdLoc 0, ILdcI4 1, IConv ConvI8, IAdd, ILdLoc 2, IConv ConvI8, IAdd, IStLoc 0
    , ILdLoc 2, ILdcI4 1, ICeq, IBrTrue (Label "fpf-ok")
    , ILdLoc 0, ILdcI8 4000000000000, IAdd, IRet
    , ILabel (Label "fpf-ok")
    , ILdLoc 0, IRet
    ]

foreignPrintOracleMethod :: CilMethod
foreignPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ILdcI8 21475644948601, ICall writeI64Site, IRet]

foreignKernelCode :: String
foreignKernelCode = unlines
  [ "foreign import ccall safe \"bench_transform\" benchTransformSafe :: Word32 -> IO Word32"
  , ""
  , "ffiCalls :: Int"
  , "ffiCalls = 10000"
  , ""
  , "ffiSeed :: Int"
  , "ffiSeed = 1"
  , ""
  , "downcalls :: Int -> Int -> IO Int64"
  , "downcalls calls seed = go 0 0"
  , "  where"
  , "    go acc i"
  , "      | i >= calls = pure acc"
  , "      | otherwise = do"
  , "          v <- benchTransformSafe (fromIntegral (seed + i))"
  , "          go (acc + fromIntegral v) (i + 1)"
  , ""
  , "finalizeRound :: Int -> Int -> IO Int64"
  , "finalizeRound calls seed = do"
  , "  count <- newIORef (0 :: Int)"
  , "  fp <- newForeignPtr nullPtr (modifyIORef' count (+ 1))"
  , "  total <- withForeignPtr fp (\\_ -> downcalls calls seed)"
  , "  _ <- evaluate total"
  , "  finalizeForeignPtr fp"
  , "  touchForeignPtr fp"
  , "  n <- readIORef count"
  , "  if n /= 1 then error \"ffi-downcall-upcall: finalizer did not run exactly once\""
  , "    else pure (total + fromIntegral seed)"
  , ""
  , "run :: Int64"
  , "run = unsafePerformIO (finalizeRound ffiCalls ffiSeed)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

foreignProgram :: CilTypeDef
foreignProgram = CilTypeDef "Bench" "Program" True True True sysObject []
  [foreignRunMethod, foreignPrintOracleMethod, fpAllocMethod, foreignPInvokeMethod]

ffiForeignPtrKernel :: RealKernel
ffiForeignPtrKernel =
  let prog = foreignProgram
      asm = mkTimedAssembly "live-ffi-foreignptr" prog [fpHandleType]
  in RealKernel
      { rkBenchmark = "ffi-downcall-upcall"
      , rkVariant = "foreignptr-finalize"
      , rkApp = "live-ffi-foreignptr"
      , rkProgram = prog
      , rkExtraTypes = [fpHandleType]
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource foreignKernelCode
      , rkExpectedStdout = "21475644948601\n"
      }

-- | All 12 tier-3 genuine kernels.
tier3Kernels :: [RealKernel]
tier3Kernels =
  [ ffiKernel
  , excKernel
  , atomicKernel
  , mvarKernel
  , stmKernel
  , ringKernel
  , enumKernel
  , excAsyncKernel
  , excCancelKernel
  , ffiSafeKernel
  , ffiCallbackKernel
  , ffiForeignPtrKernel
  ]
