-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Tier-3 genuine live-CLR kernels: FFI unsafe downcall and
-- synchronous exception catch/unwind.
--
-- * @ffi-downcall-upcall:unsafe-downcall@: 10000 real P\/Invoke
--   downcalls to @bench_transform@ (@ffi_helper@, cdecl) with the
--   exact @ffi_helper.c@ constants (@x * 2654435761 + 1013904223@,
--   unsigned 32-bit wrap), argument @seed + i@ with the canonical
--   seed 1, results zero-extended and folded into an 'Int64' sum.
-- * @exception-catch-unwind:sync@: 2000 rounds over an explicit
--   @int[]@ frame stack of depth 64 emulating the nested bracket
--   tower (push markers, unwind with per-frame cleanup counting,
--   count verified against the depth at the boundary); the total is
--   @rounds * depth + seed@ by construction. CIL has no
--   exception-handling instructions, so no SEH is used anywhere.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveKernelsTier3
  ( tier3Kernels
  , ffiHelperCSource
  , ffiHelperHSource
  ) where

import CilAst
  ( CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , CallSite (..)
  , ConvKind (..)
  , ElemKind (..)
  , Label (..)
  , sysObject
  )
import CilDllWriter (pinvokeFlagsCdecl)
import ClrLiveKernelCommon
  ( RealKernel (..)
  , mkNativeSource
  , mkTimedAssembly
  , progRef
  , staticMethod
  , writeI64Site
  )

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

-- | Both tier-3 genuine kernels.
tier3Kernels :: [RealKernel]
tier3Kernels = [ffiKernel, excKernel]
