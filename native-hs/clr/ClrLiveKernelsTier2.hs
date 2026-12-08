-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @ClrLiveKernelsTier2@: the 10 Tier-2 genuine live-CLR kernels.
--
-- Every cell is a 'RealKernel': a complete CIL assembly (built by
-- 'mkTimedAssembly' over the kernel's own @Bench.Program@ type, which
-- supplies static @Run() -> int64@ and @PrintOracle() -> void@) plus a
-- genuine Haskell oracle source (built by 'mkNativeSource' over
-- kernel-specific code defining @run :: Int64@ and
-- @printOracle :: IO ()@).
--
-- Canonical seed is 1 everywhere. Expected outputs are copied verbatim
-- from 'ClrLiveBenchCorpus'. All methods are static and non-virtual;
-- recursion uses direct @ICall@ to the kernel's own methods.
--
-- Implementation notes per kernel:
--
-- * @word-bitops:direct@ and @word-bitops:wrapper@: the LCG word stream
--   (@6364136223846793005 * x + 1442695040888963407@, wrapping @int64@
--   arithmetic identical to @Word64@) over @1000000@ words plus explicit
--   zero and extrema. Bit operations use loop-free SWAR/binary-search
--   sequences (popcount reduction, high-half/low-half search for
--   leading\/trailing zeros, shift-mask byte swap) with the narrow
--   (@Word8@\/@Word16@) and wide (@Word32@ mod @1000003@) conversions.
--   The wrapper variant routes every operation through separately named
--   static helper methods (a distinct code path mirroring the suite's
--   @NOINLINE@ wrappers) with numerically identical results.
-- * @carry-overflow:default@: @100000@ probes over the 9-word
--   zero\/one\/extrema\/seeded corpus. @plusWord2@ carry via unsigned
--   comparison, @addIntC@\/@subIntC@ carries via widened exact
--   comparison against the truncated result, residues folded identically
--   to the suite's @Integer@ reference. The native oracle evaluates the
--   same carry chain over @Word64@ (wrap test plus the signed-overflow
--   tests) with no per-probe @Integer@ reference.
-- * @integer-divmod:default@: @2000@ signed pairs around powers of two
--   (@bits = 256@) as 10-limb @u32@ magnitudes with explicit signs.
--   Inputs are built exactly (@a mod span - 2^k@ in @int64@ for small
--   @k@, @2^k - a@ limb subtraction for large @k@), division is the
--   normalised schoolbook algorithm (copied shape of the proven
--   @digits-of-e1@ 'DivSchool' with its normalise\/shift helpers),
--   @quotRem@\/@divMod@ signs follow the Haskell report, both
--   reconstructions are verified in limbs, and the signed totals fold
--   into two's-complement low 64 bits (exactly @fromInteger@ wrap).
-- * @bytearray-compare-copy:{eq,first-diff,last-diff,copy}@: @262144@
--   bytes over @16@ rounds in managed @uint8@ arrays with the exact
--   @(index + seed) mod 251@ fills, planted differences, early-exit
--   sign-only comparison, nonoverlapping copy, and destination
--   checksums. The native oracle uses strict @Data.ByteString@
--   buffers with the memcmp-backed 'compare', matching the suite's
--   'compareByteArrays#' primop.
-- * @addr-scan-copy:default@: @262144@ bytes over @16@ rounds in managed
--   @uint8@ arrays (the genuine equivalent of the suite's owned
--   buffers) with the exact @(i * 31 + seed) mod 251@ pattern (including
--   the suite's @rounds@-as-seed argument quirk), bulk copy, and
--   checksum read-back.
-- * @bignum-arith-show:arith@: @32@ rounds modulo @2^4096 - 159@ over
--   @u32@ limbs. Three-limb limbs are built exactly (generation-time
--   constant splitting), the @3x3@ product uses checked column
--   accumulation, reduction exploits @2^4096 = 159@ with a single
--   conditional subtract, and the final residue is taken mod
--   @2147483647@ by top-down Horner (exact in @int64@).
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveKernelsTier2
  ( tier2Kernels
  ) where

import CilAst
  ( CallSite (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , ConvKind (..)
  , ElemKind (..)
  , Label (..)
  , rtObject
  )
import ClrLiveKernelCommon
  ( RealKernel (..)
  , mkNativeSource
  , mkTimedAssembly
  , progRef
  , runSite
  , staticMethod
  , writeI64Site
  )
import Data.Int (Int64)

-- | The @Bench.Program@ shell: public abstract sealed, @System.Object@
-- base, no fields.
progType :: [CilMethod] -> CilTypeDef
progType ms = CilTypeDef "Bench" "Program" True True True rtObject [] ms

-- | Shared oracle printer: @PrintOracle()@ calls @Run()@ and writes the
-- single @int64@ result line with @System.Console.WriteLine(int64)@.
printOracleMethod :: CilMethod
printOracleMethod =
  staticMethod "PrintOracle" TVoid [] []
    [ ICall runSite
    , ICall writeI64Site
    , IRet
    ]

-- | Local call site into the kernel's own @Bench.Program@ type.
localSite :: String -> CilType -> [CilType] -> CallSite
localSite m ret params = CallSite progRef m False [] ret params

-- | Assemble one kernel: program type (kernel methods plus the shared
-- oracle printer), timed assembly, native oracle source, corpus stdout.
mkKernel :: String -> String -> String -> String -> [CilMethod] -> [CilTypeDef] -> String -> RealKernel
mkKernel bench variant app stdout methods extras kernelCode =
  let prog = progType (snocB3 methods printOracleMethod)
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

-- | Single-pass name tag: one left-to-right fill with no intermediate
-- @(++)@ result, value-identical to @pre ++ suf@.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
tagB3 :: String -> String -> String
tagB3 pre suf = showString pre suf

-- ---------------------------------------------------------------------------
-- word-bitops: loop-free bit operations over the LCG word stream.
-- ---------------------------------------------------------------------------

-- LCG constants (both fit in int64).
lcgMul :: Integer
lcgMul = 6364136223846793005

lcgAdd :: Integer
lcgAdd = 1442695040888963407

-- | @Next<tag>(x) -> int64@: one LCG step (wraps mod 2^64, exactly the
-- suite's @Word64@ recurrence).
nextMethod :: String -> CilMethod
nextMethod name =
  staticMethod name TInt64 [("x", TInt64)] []
    [ ILdArg 0, ILdcI8 (fromIntegral lcgMul), IMul
    , ILdcI8 (fromIntegral lcgAdd), IAdd, IRet
    ]

-- | SWAR popcount: @x -= (x>>1)&m1; x = (x&m2)+((x>>2)&m2);
-- @x = (x+(x>>4))&m4; pop = (x*0x0101...)>>56@.
-- Locals: @t@ (0, int64).
popMethod :: String -> CilMethod
popMethod name =
  staticMethod name TInt32 [("x", TInt64)]
    [CilLocal TInt64 False]
    [ ILdArg 0, ILdArg 0, ILdcI4 1, IShrUn
    , ILdcI8 6148914691236517205, IAnd, ISub, IStLoc 0
    , ILdLoc 0, ILdcI8 3689348814741910323, IAnd
    , ILdLoc 0, ILdcI4 2, IShrUn, ILdcI8 3689348814741910323, IAnd
    , IAdd, IStLoc 0
    , ILdLoc 0, ILdLoc 0, ILdcI4 4, IShrUn, IAdd
    , ILdcI8 1085102592571150095, IAnd, IStLoc 0
    , ILdLoc 0, ILdcI8 72340172838076673, IMul
    , ILdcI4 56, IShrUn, IConv ConvI4, IRet
    ]

-- | Leading zeros by binary search from the top half down, finishing
-- with two single-bit steps (so @0 -> 64@).
-- Locals: @t@ (0, int64), @c@ (1, int32).
clzMethod :: String -> CilMethod
clzMethod name =
  staticMethod name TInt32 [("x", TInt64)]
    [CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdArg 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILdLoc 0, ILdcI4 32, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-1"))
    , ILdLoc 1, ILdcI4 32, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 32, IShl, IStLoc 0
    , ILabel (Label (name ++ "-1"))
    , ILdLoc 0, ILdcI4 48, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-2"))
    , ILdLoc 1, ILdcI4 16, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 16, IShl, IStLoc 0
    , ILabel (Label (name ++ "-2"))
    , ILdLoc 0, ILdcI4 56, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-3"))
    , ILdLoc 1, ILdcI4 8, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 8, IShl, IStLoc 0
    , ILabel (Label (name ++ "-3"))
    , ILdLoc 0, ILdcI4 60, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-4"))
    , ILdLoc 1, ILdcI4 4, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 4, IShl, IStLoc 0
    , ILabel (Label (name ++ "-4"))
    , ILdLoc 0, ILdcI4 62, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-5"))
    , ILdLoc 1, ILdcI4 2, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 2, IShl, IStLoc 0
    , ILabel (Label (name ++ "-5"))
    , ILdLoc 0, ILdcI4 63, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-6"))
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IShl, IStLoc 0
    , ILabel (Label (name ++ "-6"))
    , ILdLoc 0, ILdcI4 63, IShrUn, ILdcI8 0, ICeq, IBrFalse (Label (name ++ "-7"))
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILabel (Label (name ++ "-7"))
    , ILdLoc 1, IRet
    ]

-- | Trailing zeros by binary search from the bottom half up, finishing
-- with two single-bit steps (so @0 -> 64@).
-- Locals: @t@ (0, int64), @c@ (1, int32).
ctzMethod :: String -> CilMethod
ctzMethod name =
  staticMethod name TInt32 [("x", TInt64)]
    [CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdArg 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILdLoc 0, ILdcI8 4294967295, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-1"))
    , ILdLoc 1, ILdcI4 32, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 32, IShrUn, IStLoc 0
    , ILabel (Label (name ++ "-1"))
    , ILdLoc 0, ILdcI8 65535, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-2"))
    , ILdLoc 1, ILdcI4 16, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 16, IShrUn, IStLoc 0
    , ILabel (Label (name ++ "-2"))
    , ILdLoc 0, ILdcI8 255, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-3"))
    , ILdLoc 1, ILdcI4 8, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 8, IShrUn, IStLoc 0
    , ILabel (Label (name ++ "-3"))
    , ILdLoc 0, ILdcI8 15, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-4"))
    , ILdLoc 1, ILdcI4 4, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 4, IShrUn, IStLoc 0
    , ILabel (Label (name ++ "-4"))
    , ILdLoc 0, ILdcI8 3, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-5"))
    , ILdLoc 1, ILdcI4 2, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 2, IShrUn, IStLoc 0
    , ILabel (Label (name ++ "-5"))
    , ILdLoc 0, ILdcI8 1, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-6"))
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IShrUn, IStLoc 0
    , ILabel (Label (name ++ "-6"))
    , ILdLoc 0, ILdcI8 1, IAnd, ILdcI8 0, ICeq
    , IBrFalse (Label (name ++ "-7"))
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILabel (Label (name ++ "-7"))
    , ILdLoc 1, IRet
    ]

-- | Byte swap by shift-mask recombination.
-- Locals: @t@ (0, int64).
swapMethod :: String -> CilMethod
swapMethod name =
  staticMethod name TInt64 [("x", TInt64)]
    [CilLocal TInt64 False]
    [ ILdArg 0, ILdcI8 255, IAnd, ILdcI4 56, IShl, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 8, IShrUn, ILdcI8 255, IAnd
    , ILdcI4 48, IShl, IOr, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 16, IShrUn, ILdcI8 255, IAnd
    , ILdcI4 40, IShl, IOr, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 24, IShrUn, ILdcI8 255, IAnd
    , ILdcI4 32, IShl, IOr, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 32, IShrUn, ILdcI8 255, IAnd
    , ILdcI4 24, IShl, IOr, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 40, IShrUn, ILdcI8 255, IAnd
    , ILdcI4 16, IShl, IOr, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 48, IShrUn, ILdcI8 255, IAnd
    , ILdcI4 8, IShl, IOr, IStLoc 0
    , ILdLoc 0, ILdArg 0, ILdcI4 56, IShrUn, ILdcI8 255, IAnd
    , IOr, IRet
    ]

-- | Build the six bit-operation helpers plus the mixer with the given
-- method-name prefix; returns the stepper\/mixer call sites and methods.
wordHelpers
  :: String -> (CallSite, CallSite, [CilMethod])
wordHelpers prefix =
  (nextSite, mixSite, [nextM, popM, clzM, ctzM, swapM, mixM])
  where
    nextN = tagB3 prefix "Next"
    popN = tagB3 prefix "Pop"
    clzN = tagB3 prefix "Clz"
    ctzN = tagB3 prefix "Ctz"
    swapN = tagB3 prefix "Swap"
    mixN = tagB3 prefix "Mix"
    nextSite = localSite nextN TInt64 [TInt64]
    popSite = localSite popN TInt32 [TInt64]
    clzSite = localSite clzN TInt32 [TInt64]
    ctzSite = localSite ctzN TInt32 [TInt64]
    swapSite = localSite swapN TInt64 [TInt64]
    mixSite = localSite mixN TInt64 [TInt64]
    nextM = nextMethod nextN
    popM = popMethod popN
    clzM = clzMethod clzN
    ctzM = ctzMethod ctzN
    swapM = swapMethod swapN
    -- | @Mix(w) -> int64@: pop + clz + ctz + swapped + narrow + wide.
    -- Locals: @acc@ (0), @t@ (1), both int64.
    mixM = staticMethod mixN TInt64 [("w", TInt64)]
      [CilLocal TInt64 False, CilLocal TInt64 False]
      [ ILdArg 0, ICall popSite, IConv ConvI8, IStLoc 0
      , ILdLoc 0, ILdArg 0, ICall clzSite, IConv ConvI8, IAdd, IStLoc 0
      , ILdLoc 0, ILdArg 0, ICall ctzSite, IConv ConvI8, IAdd, IStLoc 0
      , ILdLoc 0, ILdArg 0, ICall swapSite, IAdd, IStLoc 0
      , ILdArg 0, ILdcI8 255, IAnd, ILdArg 0, ILdcI8 65535, IAnd
      , IAdd, IStLoc 1
      , ILdLoc 0, ILdLoc 1, IAdd, IStLoc 0
      , ILdArg 0, ILdcI8 4294967295, IAnd, ILdcI8 1000003, IRemUn
      , ILdLoc 0, IAdd, IRet
      ]

-- | @Run@: mix @0@, @maxBound@, @minBound@, then @1000000@ LCG words
-- from seed 1. Locals: @acc@ (0), @s@ (1) int64; @i@ (2) int32.
wordRunMethod :: CallSite -> CallSite -> CilMethod
wordRunMethod nextSite mixSite =
  staticMethod "Run" TInt64 []
    [CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdcI8 0, IStLoc 0
    , ILdcI8 0, ICall mixSite, ILdLoc 0, IAdd, IStLoc 0
    , ILdcI8 (-1), ICall mixSite, ILdLoc 0, IAdd, IStLoc 0
    , ILdcI8 0, ICall mixSite, ILdLoc 0, IAdd, IStLoc 0
    , ILdcI8 1, IStLoc 1
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "w-loop")
    , ILdLoc 2, ILdcI4 1000000, IClt, IBrFalse (Label "w-done")
    , ILdLoc 1, ICall nextSite, IStLoc 1
    , ILdLoc 0, ILdLoc 1, ICall mixSite, IAdd, IStLoc 0
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "w-loop")
    , ILabel (Label "w-done")
    , ILdLoc 0, IRet
    ]

wordNative :: String
wordNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 1000000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 1000000 1)"
  , ""
  , "nextWord :: Word64 -> Word64"
  , "nextWord x = 6364136223846793005 * x + 1442695040888963407"
  , ""
  , "mixWord :: Word64 -> Int"
  , "mixWord w ="
  , "  pop + clz + ctz + fromIntegral swapped + narrow + wide"
  , "  where"
  , "    pop = popCount w"
  , "    clz = countLeadingZeros w"
  , "    ctz = countTrailingZeros w"
  , "    swapped = byteSwap64 w"
  , "    narrow = fromIntegral (fromIntegral w :: Word8)"
  , "      + fromIntegral (fromIntegral w :: Word16)"
  , "    wide = fromIntegral"
  , "      (fromIntegral (fromIntegral w :: Word32) :: Word64) `mod` 1000003"
  , ""
  , "kernel :: Int -> Int -> Int"
  , "kernel count seed = foldl' (+) 0 [mixWord w | w <- words_]"
  , "  where"
  , "    gen = take count (tail (iterate nextWord (fromIntegral seed)))"
  , "    words_ = 0 : maxBound : minBound : gen"
  ]

wordDirectKernel :: RealKernel
wordDirectKernel =
  mkKernel "word-bitops" "direct" "live-word-bitops-direct" "6450170324462725651\n"
    (snocB3 helpers (wordRunMethod nextSite mixSite)) [] wordNative
  where
    (nextSite, mixSite, helpers) = wordHelpers "D"

wordWrapperKernel :: RealKernel
wordWrapperKernel =
  mkKernel "word-bitops" "wrapper" "live-word-bitops-wrapper" "6450170324462725651\n"
    (snocB3 helpers (wordRunMethod nextSite mixSite)) [] wordNative
  where
    (nextSite, mixSite, helpers) = wordHelpers "W"

-- ---------------------------------------------------------------------------
-- carry-overflow/default: 100000 probes over the 9-word corpus.
-- ---------------------------------------------------------------------------

-- | @Run@: the 9-word corpus (zero, one, extrema, powers, seeded) with
-- the probe inlined: @plusWord2@ carry via unsigned comparison,
-- @addIntC@\/@subIntC@ carries via the @(x^s)&(y^s)@ signed-overflow
-- test (the suite's 64-bit 'Int' primops).
-- Locals: @xs@ (0, int64[9]); @accA@ (1), @x@ (2), @y@ (3), @lo@ (4),
-- @hi@ (5), @sa@ (6), @ss@ (7) int64; @i@ (8), @r1@ (9) int32;
-- @ca@ (10), @cs@ (11) int32; @accB@ (12) int64.
carryRunMethod :: CilMethod
carryRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TInt64) False
    , CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt64 False
    ]
    [ ILdcI4 9, INewArr TInt64, IStLoc 0
    , ILdLoc 0, ILdcI4 0, ILdcI8 0, IStElem ElemI8
    , ILdLoc 0, ILdcI4 1, ILdcI8 1, IStElem ElemI8
    , ILdLoc 0, ILdcI4 2, ILdcI8 (-1), IStElem ElemI8
    , ILdLoc 0, ILdcI4 3, ILdcI8 (-2), IStElem ElemI8
    , ILdLoc 0, ILdcI4 4, ILdcI8 2147483648, IStElem ElemI8
    , ILdLoc 0, ILdcI4 5, ILdcI8 4294967296, IStElem ElemI8
    , ILdLoc 0, ILdcI4 6, ILdcI8 (-9223372036854775808), IStElem ElemI8
    , ILdLoc 0, ILdcI4 7, ILdcI8 1, IStElem ElemI8
    , ILdLoc 0, ILdcI4 8, ILdcI8 1103527590, IStElem ElemI8
    , ILdcI8 0, IStLoc 1
    , ILdcI8 0, IStLoc 12
    , ILdcI4 0, IStLoc 8
    , ILabel (Label "co-loop")
    , ILdLoc 8, ILdcI4 100000, IClt, IBrFalse (Label "co-done")
    , ILdLoc 8, ILdcI4 9, IRem, IStLoc 9
    , ILdLoc 0, ILdLoc 9, ILdElem ElemI8, IStLoc 2
    , ILdLoc 8, ILdcI4 7, IMul, ILdcI4 1, IAdd
    , ILdcI4 9, IRem, IStLoc 9
    , ILdLoc 0, ILdLoc 9, ILdElem ElemI8, IStLoc 3
    , ILdLoc 2, ILdLoc 3, IAdd, IStLoc 4
    , ILdLoc 4, ILdLoc 2, ICltUn, IConv ConvI8, IStLoc 5
    , ILdLoc 1, ILdLoc 4, ILdLoc 5, IAdd, IAdd, IStLoc 1
    , ILdLoc 2, ILdLoc 3, IAdd, IStLoc 6
    , ILdLoc 2, ILdLoc 6, IXor, ILdLoc 3, ILdLoc 6, IXor, IAnd
    , ILdcI8 0, IClt, IStLoc 10
    , ILdLoc 2, ILdLoc 3, ISub, IStLoc 7
    , ILdLoc 2, ILdLoc 3, IXor, ILdLoc 2, ILdLoc 7, IXor, IAnd
    , ILdcI8 0, IClt, IStLoc 11
    , ILdLoc 6, ILdLoc 7, IAdd, ILdLoc 10, IConv ConvI8, IAdd
    , ILdLoc 11, IConv ConvI8, IAdd, ILdLoc 12, IAdd, IStLoc 12
    , ILdLoc 8, ILdcI4 1, IAdd, IStLoc 8
    , IBr (Label "co-loop")
    , ILabel (Label "co-done")
    , ILdLoc 1, ILdLoc 12, IAdd, IRet
    ]

carryNative :: String
carryNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 100000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 100000 1)"
  , ""
  , "-- 9-word corpus as a total index function (no list, no indexing)."
  , "wordAt :: Int -> Int -> Word64"
  , "wordAt seed 0 = 0"
  , "wordAt seed 1 = 1"
  , "wordAt seed 2 = maxBound"
  , "wordAt seed 3 = maxBound - 1"
  , "wordAt seed 4 = 2 ^ (31 :: Int)"
  , "wordAt seed 5 = 2 ^ (32 :: Int)"
  , "wordAt seed 6 = 2 ^ (63 :: Int)"
  , "wordAt seed 7 = fromIntegral (abs seed `mod` 2 ^ (31 :: Int))"
  , "wordAt seed _ ="
  , "  fromIntegral ((abs seed * 1103515245 + 12345) `mod` 2 ^ (62 :: Int))"
  , ""
  , "-- One probe: plusWord2# carry via the unsigned wrap test plus the"
  , "-- addIntC#/subIntC# signed-overflow tests, exactly the CIL"
  , "-- carry-chain residues (no per-probe Integer reference)."
  , "probe :: Word64 -> Word64 -> (Int, Int)"
  , "probe x y = (fromIntegral lo + fromIntegral hi, sa + ss + cAdd + cSub)"
  , "  where"
  , "    lo = x + y"
  , "    hi = if lo < x then 1 else 0"
  , "    xi = fromIntegral x :: Int"
  , "    yi = fromIntegral y :: Int"
  , "    sa = xi + yi"
  , "    ss = xi - yi"
  , "    cAdd = if (xi `xor` sa) .&. (yi `xor` sa) < 0 then 1 else 0"
  , "    cSub = if (xi `xor` yi) .&. (xi `xor` ss) < 0 then 1 else 0"
  , ""
  , "kernel :: Int -> Int -> Int"
  , "kernel pairs seed = go 0 0 0"
  , "  where"
  , "    w0 = wordAt seed 0"
  , "    w1 = wordAt seed 1"
  , "    w2 = wordAt seed 2"
  , "    w3 = wordAt seed 3"
  , "    w4 = wordAt seed 4"
  , "    w5 = wordAt seed 5"
  , "    w6 = wordAt seed 6"
  , "    w7 = wordAt seed 7"
  , "    w8 = wordAt seed 8"
  , "    at j = case j of"
  , "      0 -> w0"
  , "      1 -> w1"
  , "      2 -> w2"
  , "      3 -> w3"
  , "      4 -> w4"
  , "      5 -> w5"
  , "      6 -> w6"
  , "      7 -> w7"
  , "      _ -> w8"
  , "    go !accA !accB !i"
  , "      | i >= pairs = accA + accB"
  , "      | otherwise ="
  , "          let j = i `mod` 9"
  , "              (da, db) = probe (at j) (at ((j * 7 + 1) `mod` 9))"
  , "          in go (accA + da) (accB + db) (i + 1)"
  ]

carryKernel :: RealKernel
carryKernel =
  mkKernel "carry-overflow" "default" "live-carry-overflow-default"
    "335373469987319\n"
    [carryRunMethod] [] carryNative

-- ---------------------------------------------------------------------------
-- integer-divmod/default: 2000 signed pairs around powers of two.
-- ---------------------------------------------------------------------------
--
-- All magnitudes are 10-limb little-endian @u32@ arrays with an explicit
-- @+1@\/@-1@ sign. Inputs are built exactly (@a mod span - 2^k@ in
-- @int64@ for small @k@, @2^k - a@ limb subtraction for large @k@),
-- division is the normalised schoolbook algorithm (same shape as the
-- proven @digits-of-e1@ 'DivSchool' with its normalise\/shift helpers),
-- @quotRem@\/@divMod@ signs follow the Haskell report, both
-- reconstructions are verified in limbs, and the signed totals fold
-- into two's-complement low 64 bits (exactly @fromInteger@ wrap).

-- | Call sites for the divmod helpers (all static on @Bench.Program@).
idTrimSite, idShlSite, idShrSite, idNormSite, idDivSite, idCmpSite,
  idSubSite, idAddSite, idChkSite, idPowSite, idMagSite, idCopySite :: CallSite
idTrimSite = localSite "IDTrimLen" TInt32 [TSzArray TInt32, TInt32]
idShlSite = localSite "IDShlLimbs" TVoid [TSzArray TInt32, TInt32, TInt32]
idShrSite = localSite "IDShrLimbs" TVoid [TSzArray TInt32, TInt32, TInt32]
idNormSite = localSite "IDNormShift" TInt32 [TSzArray TInt32, TInt32]
idDivSite = localSite "IDDivSchool" TVoid
  [TSzArray TInt32, TSzArray TInt32, TInt32, TSzArray TInt32, TInt32]
idCmpSite = localSite "IDCmpMag" TInt32 [TSzArray TInt32, TSzArray TInt32]
idSubSite = localSite "IDSubMag" TInt32
  [TSzArray TInt32, TSzArray TInt32, TSzArray TInt32]
idAddSite = localSite "IDAddS" TInt32
  [TSzArray TInt32, TInt32, TSzArray TInt32, TInt32, TSzArray TInt32]
idChkSite = localSite "IDMulAddCheck" TInt32
  [TSzArray TInt32, TSzArray TInt32, TSzArray TInt32, TSzArray TInt32]
idPowSite = localSite "IDBuildPow2MinusA" TVoid
  [TSzArray TInt32, TInt64, TInt32]
idMagSite = localSite "IDI64ToMag" TInt32 [TSzArray TInt32, TInt64]
idCopySite = localSite "IDCopy10" TVoid [TSzArray TInt32, TSzArray TInt32]

-- | @IDTrimLen(a, mx) -> int32@: significant length.
-- Locals: @len@ (0, int32).
idTrimMethod :: CilMethod
idTrimMethod =
  staticMethod "IDTrimLen" TInt32 [("a", TSzArray TInt32), ("mx", TInt32)]
    [CilLocal TInt32 False]
    [ ILdArg 1, IStLoc 0
    , ILabel (Label "idt-loop")
    , ILdLoc 0, ILdcI4 0, ICgt, IBrFalse (Label "idt-done")
    , ILdArg 0, ILdLoc 0, ILdcI4 1, ISub, ILdElem ElemI4
    , ILdcI4 0, ICeq, IBrFalse (Label "idt-done")
    , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
    , IBr (Label "idt-loop")
    , ILabel (Label "idt-done")
    , ILdLoc 0, IRet
    ]

-- | @IDShlLimbs(a, len, s)@: shift left by @s@ bits in place.
-- Locals: @i@ (0, int32), @carry@ (1, int64), @val@ (2, int64).
idShlMethod :: CilMethod
idShlMethod =
  staticMethod "IDShlLimbs" TVoid
    [("a", TSzArray TInt32), ("len", TInt32), ("s", TInt32)]
    [ CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    ]
    [ ILdArg 2, ILdcI4 0, ICeq, IBrTrue (Label "ids-done")
    , ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "ids-loop")
    , ILdLoc 0, ILdArg 1, IClt, IBrFalse (Label "ids-done")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU4, IConv ConvU8, ILdArg 2, IShl
    , ILdLoc 1, IOr, IStLoc 2
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
    , ILdLoc 2, ILdcI4 32, IShrUn, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "ids-loop")
    , ILabel (Label "ids-done")
    , IRet
    ]

-- | @IDShrLimbs(a, len, s)@: shift right by @s@ bits in place.
-- Locals: @i@ (0, int32), @carry@ (1, int64), @cur@ (2, int64),
-- @mask@ (3, int64).
idShrMethod :: CilMethod
idShrMethod =
  staticMethod "IDShrLimbs" TVoid
    [("a", TSzArray TInt32), ("len", TInt32), ("s", TInt32)]
    [ CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    ]
    [ ILdArg 2, ILdcI4 0, ICeq, IBrTrue (Label "idr-done")
    , ILdcI8 1, ILdArg 2, IShl, ILdcI8 1, ISub, IStLoc 3
    , ILdcI8 0, IStLoc 1
    , ILdArg 1, ILdcI4 1, ISub, IStLoc 0
    , ILabel (Label "idr-loop")
    , ILdLoc 0, ILdcI4 0, IClt, IBrTrue (Label "idr-done")
    , ILdLoc 1, ILdcI4 32, IShl
    , ILdArg 0, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
    , IOr, IStLoc 2
    , ILdArg 0, ILdLoc 0, ILdLoc 2, ILdArg 2, IShrUn
    , IConv ConvU4, IStElem ElemI4
    , ILdLoc 2, ILdLoc 3, IAnd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
    , IBr (Label "idr-loop")
    , ILabel (Label "idr-done")
    , IRet
    ]

-- | @IDNormShift(v, n) -> int32@: doubling count making the top limb
-- @>= 2^31@. Locals: @s@ (0, int32), @t@ (1, int64).
idNormMethod :: CilMethod
idNormMethod =
  staticMethod "IDNormShift" TInt32 [("v", TSzArray TInt32), ("n", TInt32)]
    [ CilLocal TInt32 False
    , CilLocal TInt64 False
    ]
    [ ILdcI4 0, IStLoc 0
    , ILdArg 0, ILdArg 1, ILdcI4 1, ISub, ILdElem ElemU4, IConv ConvU8, IStLoc 1
    , ILabel (Label "idn-loop")
    , ILdLoc 1, ILdcI8 2147483648, IClt, IBrFalse (Label "idn-done")
    , ILdLoc 1, ILdLoc 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "idn-loop")
    , ILabel (Label "idn-done")
    , ILdLoc 0, IRet
    ]

-- | @IDDivSchool(q, u, m, v, n)@: normalised schoolbook division;
-- quotient limbs into @q@, remainder left in @u@.
-- Locals: @j@ (0), @i@ (1) int32; @qhat@ (2), @num@ (3), @p@ (4),
-- @carry@ (5), @borrow@ (6), @sub@ (7), @u@ (8), @carry2@ (9) int64;
-- @iter@ (10, int32).
idDivMethod :: CilMethod
idDivMethod =
  staticMethod "IDDivSchool" TVoid
    [ ("q", TSzArray TInt32)
    , ("u", TSzArray TInt32)
    , ("m", TInt32)
    , ("v", TSzArray TInt32)
    , ("n", TInt32)
    ]
  [ CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt32 False
  ]
  [ ILdArg 2, ILdArg 4, ISub, IStLoc 0
  , ILabel (Label "idv-j")
  , ILdLoc 0, ILdcI4 0, IClt, IBrTrue (Label "idv-done")
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdElem ElemU4, IConv ConvU8
  , ILdcI8 4294967296, IMul
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdcI4 1, ISub
  , ILdElem ElemU4, IConv ConvU8, IAdd, IStLoc 3
  , ILdLoc 3, ILdArg 3, ILdArg 4, ILdcI4 1, ISub
  , ILdElem ElemU4, IConv ConvU8, IDivUn, IStLoc 2
  , ILdLoc 2, ILdcI8 4294967296, ICltUn, IBrTrue (Label "idv-nocap")
  , ILdcI8 4294967295, IStLoc 2
  , ILabel (Label "idv-nocap")
  , ILdcI8 0, IStLoc 5
  , ILdcI8 0, IStLoc 6
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "idv-mulloop")
  , ILdLoc 1, ILdArg 4, IClt, IBrFalse (Label "idv-muldone")
  , ILdLoc 2, ILdArg 3, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
  , IMul, ILdLoc 5, IAdd, IStLoc 4
  , ILdLoc 4, ILdcI8 4294967296, IDivUn, IStLoc 5
  , ILdLoc 4, IConv ConvU4, IConv ConvU8, ILdLoc 6, IAdd, IStLoc 7
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd, ILdElem ElemU4, IConv ConvU8, IStLoc 8
  , ILdLoc 8, ILdLoc 7, ICltUn, IConv ConvI8, IStLoc 6
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd
  , ILdLoc 8, ILdLoc 7, ISub, IConv ConvU4, IStElem ElemI4
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "idv-mulloop")
  , ILabel (Label "idv-muldone")
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdElem ElemU4, IConv ConvU8, IStLoc 8
  , ILdLoc 5, ILdLoc 6, IAdd, IStLoc 7
  , ILdLoc 8, ILdLoc 7, ICltUn, IConv ConvI8, IStLoc 6
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd
  , ILdLoc 8, ILdLoc 7, ISub, IConv ConvU4, IStElem ElemI4
  , ILdcI4 0, IStLoc 10
  , ILabel (Label "idv-corr")
  , ILdLoc 6, ILdcI8 0, ICeq, IBrTrue (Label "idv-noadd")
  , ILdLoc 10, ILdcI4 8, ICgt, IBrTrue (Label "idv-noadd")
  , ILdLoc 10, ILdcI4 1, IAdd, IStLoc 10
  , ILdLoc 2, ILdcI8 1, ISub, IStLoc 2
  , ILdcI8 0, IStLoc 9
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "idv-addloop")
  , ILdLoc 1, ILdArg 4, IClt, IBrFalse (Label "idv-adddone")
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd, ILdElem ElemU4, IConv ConvU8
  , ILdArg 3, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
  , IAdd, ILdLoc 9, IAdd, IStLoc 4
  , ILdLoc 4, ILdcI8 4294967296, IDivUn, IStLoc 9
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd
  , ILdLoc 4, IConv ConvU4, IStElem ElemI4
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "idv-addloop")
  , ILabel (Label "idv-adddone")
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdElem ElemU4, IConv ConvU8, IStLoc 8
  , ILdLoc 8, ILdLoc 9, IAdd, IStLoc 7
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd
  , ILdLoc 7, IConv ConvU4, IStElem ElemI4
  , ILdLoc 7, ILdcI8 4294967296, ICltUn, IConv ConvI8, IStLoc 6
  , IBr (Label "idv-corr")
  , ILabel (Label "idv-noadd")
  , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
  , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
  , IBr (Label "idv-j")
  , ILabel (Label "idv-done")
  , IRet
  ]

-- | @IDCmpMag(a, b) -> int32@: sign of @|a| - |b|@ over 10 limbs.
-- Locals: @ta@ (0), @tb@ (1), @j@ (2) int32;
-- @av@ (3), @bv@ (4) int64.
idCmpMethod :: CilMethod
idCmpMethod =
  staticMethod "IDCmpMag" TInt32 [("a", TSzArray TInt32), ("b", TSzArray TInt32)]
    [ CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt64 False, CilLocal TInt64 False
    ]
    [ ILdArg 0, ILdcI4 10, ICall idTrimSite, IStLoc 0
    , ILdArg 1, ILdcI4 10, ICall idTrimSite, IStLoc 1
    , ILdLoc 0, ILdLoc 1, ICeq, IBrFalse (Label "icm-diff")
    , ILdLoc 0, ILdcI4 1, ISub, IStLoc 2
    , ILabel (Label "icm-loop")
    , ILdLoc 2, ILdcI4 0, IClt, IBrTrue (Label "icm-zero")
    , ILdArg 0, ILdLoc 2, ILdElem ElemU4, IConv ConvU8, IStLoc 3
    , ILdArg 1, ILdLoc 2, ILdElem ElemU4, IConv ConvU8, IStLoc 4
    , ILdLoc 3, ILdLoc 4, ICeq, IBrFalse (Label "icm-ne")
    , ILdLoc 2, ILdcI4 1, ISub, IStLoc 2
    , IBr (Label "icm-loop")
    , ILabel (Label "icm-ne")
    , ILdLoc 3, ILdLoc 4, ICltUn, IBrTrue (Label "icm-neg")
    , ILdcI4 1, IRet
    , ILabel (Label "icm-neg")
    , ILdcI4 (-1), IRet
    , ILabel (Label "icm-zero")
    , ILdcI4 0, IRet
    , ILabel (Label "icm-diff")
    , ILdLoc 0, ILdLoc 1, ICgt, IBrTrue (Label "icm-one")
    , ILdcI4 (-1), IRet
    , ILabel (Label "icm-one")
    , ILdcI4 1, IRet
    ]

-- | @IDSubMag(d, a, b) -> int32@: @d = a - b@ with borrow out.
-- Locals: @i@ (0, int32), @borr@ (1), @sub@ (2), @uj@ (3) int64.
idSubMethod :: CilMethod
idSubMethod =
  staticMethod "IDSubMag" TInt32
    [ ("d", TSzArray TInt32)
    , ("a", TSzArray TInt32)
    , ("b", TSzArray TInt32)
    ]
    [ CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    ]
    [ ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "isb-loop")
    , ILdLoc 0, ILdcI4 10, IClt, IBrFalse (Label "isb-done")
    , ILdArg 2, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 1, IAdd, IStLoc 2
    , ILdArg 1, ILdLoc 0, ILdElem ElemU4, IConv ConvU8, IStLoc 3
    , ILdArg 0, ILdLoc 0, ILdLoc 3, ILdLoc 2, ISub
    , IConv ConvU4, IStElem ElemI4
    , ILdLoc 3, ILdLoc 2, ICltUn, IConv ConvI8, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "isb-loop")
    , ILabel (Label "isb-done")
    , ILdLoc 1, IConv ConvI4, IRet
    ]

-- | @IDAddS(dst, sa, a, sb, b) -> int32@: signed 10-limb add with the
-- result sign returned (@dst@ always fully written).
-- Locals: @i@ (0, int32), @c@ (1), @v@ (2) int64, @cmp@ (3, int32).
idAddMethod :: CilMethod
idAddMethod =
  staticMethod "IDAddS" TInt32
    [ ("dst", TSzArray TInt32)
    , ("sa", TInt32)
    , ("a", TSzArray TInt32)
    , ("sb", TInt32)
    , ("b", TSzArray TInt32)
    ]
    [ CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt32 False
    ]
    [ ILdArg 1, ILdArg 3, ICeq, IBrFalse (Label "ias-sub")
    , ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "ias-loop")
    , ILdLoc 0, ILdcI4 10, IClt, IBrFalse (Label "ias-done")
    , ILdArg 2, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
    , ILdArg 4, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
    , IAdd, ILdLoc 1, IAdd, IStLoc 2
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
    , ILdLoc 2, ILdcI4 32, IShrUn, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "ias-loop")
    , ILabel (Label "ias-done")
    , ILdArg 1, IRet
    , ILabel (Label "ias-sub")
    , ILdArg 2, ILdArg 4, ICall idCmpSite, IStLoc 3
    , ILdLoc 3, ILdcI4 0, IClt, IBrTrue (Label "ias-neg")
    , ILdArg 0, ILdArg 2, ILdArg 4, ICall idSubSite, IPop
    , ILdArg 1, IRet
    , ILabel (Label "ias-neg")
    , ILdArg 0, ILdArg 4, ILdArg 2, ICall idSubSite, IPop
    , ILdArg 3, IRet
    ]

-- | @IDCopy10(d, s)@: copy 10 limbs. Locals: @i@ (0, int32).
idCopyMethod :: CilMethod
idCopyMethod =
  staticMethod "IDCopy10" TVoid
    [("d", TSzArray TInt32), ("s", TSzArray TInt32)]
    [CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "icp-loop")
    , ILdLoc 0, ILdcI4 10, IClt, IBrFalse (Label "icp-done")
    , ILdArg 0, ILdLoc 0, ILdArg 1, ILdLoc 0, ILdElem ElemI4, IStElem ElemI4
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "icp-loop")
    , ILabel (Label "icp-done")
    , IRet
    ]

-- | @IDBuildPow2MinusA(dst, a, k)@: @dst = 2^k - a@ over 10 limbs
-- (@dst@ must be zeroed; @0 <= a < 2^k@, @k <= 256@).
-- Locals: @s@ (0, int32[10]), @j@ (1, int32).
idPowMethod :: CilMethod
idPowMethod =
  staticMethod "IDBuildPow2MinusA" TVoid
    [ ("dst", TSzArray TInt32)
    , ("a", TInt64)
    , ("k", TInt32)
    ]
    [ CilLocal (TSzArray TInt32) False
    , CilLocal TInt32 False
    ]
    [ ILdcI4 10, INewArr TInt32, IStLoc 0
    , ILdLoc 0, ILdcI4 0, ILdArg 1, IConv ConvU4, IStElem ElemI4
    , ILdLoc 0, ILdcI4 1, ILdArg 1, ILdcI4 32, IShrUn
    , IConv ConvU4, IStElem ElemI4
    , ILdArg 0, ILdArg 2, ILdcI4 5, IShrUn
    , ILdArg 0, ILdArg 2, ILdcI4 5, IShrUn, ILdElem ElemI4
    , ILdcI4 1, ILdArg 2, ILdcI4 31, IAnd, IShl, IOr, IStElem ElemI4
    , ILdArg 0, ILdArg 0, ILdLoc 0, ICall idSubSite, IPop
    , IRet
    ]

-- | @IDI64ToMag(dst, v) -> int32@: magnitude limbs plus the sign
-- (@dst@ must be zeroed). Locals: @neg@ (0, int32), @vv@ (1, int64).
idMagMethod :: CilMethod
idMagMethod =
  staticMethod "IDI64ToMag" TInt32 [("dst", TSzArray TInt32), ("v", TInt64)]
    [CilLocal TInt32 False, CilLocal TInt64 False]
    [ ILdArg 1, ILdcI8 0, IClt, IStLoc 0
    , ILdArg 1, IStLoc 1
    , ILdLoc 0, IBrFalse (Label "img-pos")
    , ILdLoc 1, INeg, IStLoc 1
    , ILabel (Label "img-pos")
    , ILdArg 0, ILdcI4 0, ILdLoc 1, IConv ConvU4, IStElem ElemI4
    , ILdArg 0, ILdcI4 1, ILdLoc 1, ILdcI4 32, IShrUn
    , IConv ConvU4, IStElem ElemI4
    , ILdcI4 1, ILdLoc 0, ILdcI4 2, IMul, ISub, IRet
    ]

-- | @IDMulAddCheck(a, b, c, n) -> int32@: @1@ iff @a*b + c == n@ over
-- 10-limb magnitudes (22-limb product scratch).
-- Locals: @p@ (0, int64[22]); @i@ (1), @j@ (2), @k@ (3) int32;
-- @t@ (4), @s@ (5), @c1@ (6), @v@ (7) int64; @bad@ (8, int32).
idChkMethod :: CilMethod
idChkMethod =
  staticMethod "IDMulAddCheck" TInt32
    [ ("a", TSzArray TInt32)
    , ("b", TSzArray TInt32)
    , ("c", TSzArray TInt32)
    , ("n", TSzArray TInt32)
    ]
    [ CilLocal (TSzArray TInt64) False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False
    ]
    [ ILdcI4 22, INewArr TInt64, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "imc-iloop")
    , ILdLoc 1, ILdcI4 10, IClt, IBrFalse (Label "imc-addc")
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "imc-jloop")
    , ILdLoc 2, ILdcI4 10, IClt, IBrFalse (Label "imc-inext")
    , ILdArg 0, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
    , ILdArg 1, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , IMul, IStLoc 4
    , ILdLoc 1, ILdLoc 2, IAdd, IStLoc 3
    , ILdLoc 0, ILdLoc 3, ILdElem ElemI8
    , ILdLoc 4, ILdcI8 4294967295, IAnd, IAdd, IStLoc 5
    , ILdLoc 5, ILdLoc 4, ILdcI8 4294967295, IAnd, ICltUn, IConv ConvI8
    , ILdLoc 5, ILdcI4 32, IShrUn, IAdd, IStLoc 6
    , ILdLoc 0, ILdLoc 3, ILdLoc 5, ILdcI8 4294967295, IAnd
    , IStElem ElemI8
    , ILdLoc 6, ILdLoc 4, ILdcI4 32, IShrUn, IAdd, IStLoc 7
    , ILdLoc 0, ILdLoc 3, ILdcI4 1, IAdd, ILdElem ElemI8
    , ILdLoc 7, IAdd, IStLoc 5
    , ILdLoc 5, ILdLoc 7, ICltUn, IConv ConvI8
    , ILdLoc 5, ILdcI4 32, IShrUn, IAdd, IStLoc 6
    , ILdLoc 0, ILdLoc 3, ILdcI4 1, IAdd
    , ILdLoc 5, ILdcI8 4294967295, IAnd, IStElem ElemI8
    , ILdLoc 0, ILdLoc 3, ILdcI4 2, IAdd
    , ILdLoc 0, ILdLoc 3, ILdcI4 2, IAdd, ILdElem ElemI8
    , ILdLoc 6, IAdd
    , IStElem ElemI8
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "imc-jloop")
    , ILabel (Label "imc-inext")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "imc-iloop")
    , ILabel (Label "imc-addc")
    , ILdcI8 0, IStLoc 6
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "imc-cloop")
    , ILdLoc 1, ILdcI4 10, IClt, IBrFalse (Label "imc-ccarry")
    , ILdLoc 0, ILdLoc 1, ILdElem ElemI8
    , ILdArg 2, ILdLoc 1, ILdElem ElemU4, IConv ConvU8, IAdd
    , ILdLoc 6, IAdd, IStLoc 5
    , ILdLoc 0, ILdLoc 1, ILdLoc 5, ILdcI8 4294967295, IAnd, IStElem ElemI8
    , ILdLoc 5, ILdcI4 32, IShrUn, IStLoc 6
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "imc-cloop")
    , ILabel (Label "imc-ccarry")
    , ILdLoc 1, ILdcI4 22, IClt, IBrFalse (Label "imc-cmp")
    , ILdLoc 0, ILdLoc 1, ILdElem ElemI8
    , ILdLoc 6, IAdd, IStLoc 5
    , ILdLoc 0, ILdLoc 1, ILdLoc 5, ILdcI8 4294967295, IAnd, IStElem ElemI8
    , ILdLoc 5, ILdcI4 32, IShrUn, IStLoc 6
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "imc-ccarry")
    , ILabel (Label "imc-cmp")
    , ILdcI4 0, IStLoc 8
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "imc-kloop")
    , ILdLoc 1, ILdcI4 10, IClt, IBrFalse (Label "imc-hi")
    , ILdLoc 0, ILdLoc 1, ILdElem ElemI8, ILdcI8 4294967295, IAnd
    , ILdArg 3, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
    , ICeq, IBrTrue (Label "imc-kok")
    , ILdcI4 1, IStLoc 8
    , ILabel (Label "imc-kok")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "imc-kloop")
    , ILabel (Label "imc-hi")
    , ILdcI4 10, IStLoc 1
    , ILabel (Label "imc-hloop")
    , ILdLoc 1, ILdcI4 22, IClt, IBrFalse (Label "imc-verdict")
    , ILdLoc 0, ILdLoc 1, ILdElem ElemI8, ILdcI8 0, ICeq
    , IBrTrue (Label "imc-hok")
    , ILdcI4 1, IStLoc 8
    , ILabel (Label "imc-hok")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "imc-hloop")
    , ILabel (Label "imc-verdict")
    , ILdLoc 8, ILdcI4 0, ICeq, IRet
    ]

-- | @Run@: 2000 signed pairs, schoolbook division with in-limb
-- reconstruction checks, signed totals folded to low 64 bits.
-- Locals: @nmag@ (0), @dmag@ (1), @q@ (2), @u@ (3), @v@ (4), @q2@ (5),
-- @mm@ (6), @accA@ (7), @accB@ (8), @f@ (9), @tmp@ (10), @one@ (11)
-- int32 arrays; @i@ (12), @k@ (13), @nsign@ (14), @dsign@ (15),
-- @qsign@ (16), @rsign@ (17), @q2sign@ (18), @msign@ (19), @nlen@ (20),
-- @dlen@ (21), @shift@ (22), @ok@ (23), @rzero@ (24), @mzero@ (25),
-- @accAsign@ (26), @accBsign@ (27), @j@ (32) int32; @aN@ (28),
-- @aD@ (29), @span@ (30), @tmp64@ (31) int64.
idivRunMethod :: CilMethod
idivRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False
    ]
    [ ILdcI4 10, INewArr TInt32, IStLoc 7
    , ILdcI4 10, INewArr TInt32, IStLoc 8
    , ILdcI4 10, INewArr TInt32, IStLoc 9
    , ILdcI4 10, INewArr TInt32, IStLoc 10
    , ILdcI4 10, INewArr TInt32, IStLoc 11
    , ILdLoc 11, ILdcI4 0, ILdcI4 1, IStElem ElemI4
    , ILdcI4 1, IStLoc 26
    , ILdcI4 1, IStLoc 27
    , ILdcI4 1, IStLoc 23
    , ILdcI4 0, IStLoc 12
    , ILabel (Label "idm-loop")
    , ILdLoc 12, ILdcI4 2000, IClt, IBrFalse (Label "idm-done")
    , ILdcI8 1103515245, ILdLoc 12, IConv ConvI8
    , ILdcI8 12345, IMul, IAdd, IStLoc 28
    , ILdLoc 12, ILdcI4 1, IAdd, ILdcI4 256, IRem
    , ILdcI4 1, IAdd, IStLoc 13
    , ILdcI8 8828121960, ILdLoc 12, ILdcI4 3, IMul, ILdcI4 1, IAdd
    , IConv ConvI8, ILdcI8 12345, IMul, IAdd, IStLoc 29
    , ILdLoc 13, ILdcI4 40, IClt, IBrTrue (Label "idm-pathA")
    , ILdcI4 10, INewArr TInt32, IStLoc 0
    , ILdLoc 0, ILdLoc 28, ILdLoc 13, ICall idPowSite
    , ILdcI4 (-1), IStLoc 14
    , ILdcI4 10, INewArr TInt32, IStLoc 1
    , ILdLoc 1, ILdLoc 29, ILdLoc 13, ICall idPowSite
    , ILdcI4 (-1), IStLoc 15
    , IBr (Label "idm-join")
    , ILabel (Label "idm-pathA")
    , ILdcI8 1, ILdLoc 13, ILdcI4 1, IAdd, IShl
    , ILdcI8 1, IAdd, IStLoc 30
    , ILdcI8 1, ILdLoc 13, IShl, IStLoc 31
    , ILdcI4 10, INewArr TInt32, IStLoc 0
    , ILdLoc 0, ILdLoc 28, ILdLoc 30, IRem, ILdLoc 31, ISub
    , ICall idMagSite, IStLoc 14
    , ILdcI4 10, INewArr TInt32, IStLoc 1
    , ILdLoc 29, ILdLoc 30, IRem, ILdLoc 31, ISub, IStLoc 31
    , ILdLoc 31, ILdcI8 0, ICeq, IBrFalse (Label "idm-dkeep")
    , ILdcI8 1, IStLoc 31
    , ILabel (Label "idm-dkeep")
    , ILdLoc 1, ILdLoc 31, ICall idMagSite, IStLoc 15
    , ILabel (Label "idm-join")
    , ILdLoc 0, ILdcI4 10, ICall idTrimSite, IStLoc 20
    , ILdLoc 1, ILdcI4 10, ICall idTrimSite, IStLoc 21
    , ILdcI4 10, INewArr TInt32, IStLoc 2
    , ILdcI4 11, INewArr TInt32, IStLoc 3
    , ILdcI4 10, INewArr TInt32, IStLoc 4
    , ILdcI4 10, INewArr TInt32, IStLoc 5
    , ILdcI4 10, INewArr TInt32, IStLoc 6
    , ILdLoc 3, ILdLoc 0, ICall idCopySite
    , ILdLoc 4, ILdLoc 1, ICall idCopySite
    , ILdLoc 4, ILdLoc 21, ICall idNormSite, IStLoc 22
    , ILdLoc 3, ILdLoc 20, ILdcI4 1, IAdd, ILdLoc 22, ICall idShlSite
    , ILdLoc 4, ILdLoc 21, ILdLoc 22, ICall idShlSite
    , ILdLoc 2, ILdLoc 3, ILdLoc 20, ILdLoc 4, ILdLoc 21, ICall idDivSite
    , ILdLoc 21, IStLoc 32
    , ILabel (Label "idm-zloop")
    , ILdLoc 32, ILdcI4 11, IClt, IBrFalse (Label "idm-zdone")
    , ILdLoc 3, ILdLoc 32, ILdcI4 0, IStElem ElemI4
    , ILdLoc 32, ILdcI4 1, IAdd, IStLoc 32
    , IBr (Label "idm-zloop")
    , ILabel (Label "idm-zdone")
    , ILdLoc 3, ILdcI4 11, ILdLoc 22, ICall idShrSite
    , ILdLoc 2, ILdcI4 10, ICall idTrimSite, ILdcI4 0, ICeq
    , IBrTrue (Label "idm-qzero")
    , ILdLoc 14, ILdLoc 15, IMul, IStLoc 16
    , IBr (Label "idm-qdone")
    , ILabel (Label "idm-qzero")
    , ILdcI4 1, IStLoc 16
    , ILabel (Label "idm-qdone")
    , ILdLoc 3, ILdcI4 10, ICall idTrimSite, ILdcI4 0, ICeq, IStLoc 24
    , ILdLoc 24, IBrTrue (Label "idm-rzero")
    , ILdLoc 14, IStLoc 17
    , IBr (Label "idm-rdone")
    , ILabel (Label "idm-rzero")
    , ILdcI4 1, IStLoc 17
    , ILabel (Label "idm-rdone")
    , ILdLoc 24, IBrTrue (Label "idm-rz")
    , ILdLoc 17, ILdLoc 15, ICeq, IBrTrue (Label "idm-same")
    , ILdLoc 5, ILdcI4 1, ILdLoc 2, ILdcI4 1, ILdLoc 11
    , ICall idAddSite, IPop
    , ILdcI4 (-1), IStLoc 18
    , ILdLoc 6, ILdLoc 1, ILdLoc 3, ICall idSubSite, IPop
    , ILdLoc 15, IStLoc 19
    , ILdcI4 0, IStLoc 25
    , IBr (Label "idm-divdone")
    , ILabel (Label "idm-same")
    , ILdLoc 5, ILdLoc 2, ICall idCopySite
    , ILdLoc 6, ILdLoc 3, ICall idCopySite
    , ILdLoc 16, IStLoc 18
    , ILdLoc 17, IStLoc 19
    , ILdcI4 0, IStLoc 25
    , IBr (Label "idm-divdone")
    , ILabel (Label "idm-rz")
    , ILdLoc 5, ILdLoc 2, ICall idCopySite
    , ILdLoc 16, IStLoc 18
    , ILdcI4 1, IStLoc 25
    , ILdcI4 1, IStLoc 19
    , ILabel (Label "idm-divdone")
    , ILdLoc 23, ILdLoc 2, ILdLoc 1, ILdLoc 3, ILdLoc 0
    , ICall idChkSite, IAnd, IStLoc 23
    , ILdLoc 23, ILdLoc 3, ILdLoc 1, ICall idCmpSite
    , ILdcI4 0, IClt, IAnd, IStLoc 23
    , ILdLoc 23, ILdLoc 24, ILdLoc 17, ILdLoc 14, ICeq, IOr, IAnd, IStLoc 23
    , ILdLoc 24, IBrTrue (Label "idm-chksame")
    , ILdLoc 17, ILdLoc 15, ICeq, IBrTrue (Label "idm-chksame")
    , ILdLoc 23, ILdLoc 11, ILdLoc 3, ILdLoc 6, ILdLoc 1
    , ICall idChkSite, IAnd, IStLoc 23
    , ILdLoc 23, ILdLoc 11, ILdLoc 2, ILdLoc 11, ILdLoc 5
    , ICall idChkSite, IAnd, IStLoc 23
    , IBr (Label "idm-chkdone")
    , ILabel (Label "idm-chksame")
    , ILdLoc 23, ILdLoc 5, ILdLoc 1, ILdLoc 6, ILdLoc 0
    , ICall idChkSite, IAnd, IStLoc 23
    , ILabel (Label "idm-chkdone")
    , ILdLoc 23, ILdLoc 6, ILdLoc 1, ICall idCmpSite
    , ILdcI4 0, IClt, IAnd, IStLoc 23
    , ILdLoc 23, ILdLoc 25, ILdLoc 19, ILdLoc 15, ICeq, IOr, IAnd, IStLoc 23
    , ILdLoc 10, ILdLoc 16, ILdLoc 2, ILdLoc 18, ILdLoc 5
    , ICall idAddSite, IStLoc 32
    , ILdLoc 7, ILdLoc 26, ILdLoc 7, ILdLoc 32, ILdLoc 10
    , ICall idAddSite, IStLoc 26
    , ILdLoc 10, ILdLoc 17, ILdLoc 3, ILdLoc 19, ILdLoc 6
    , ICall idAddSite, IStLoc 32
    , ILdLoc 8, ILdLoc 27, ILdLoc 8, ILdLoc 32, ILdLoc 10
    , ICall idAddSite, IStLoc 27
    , ILdLoc 12, ILdcI4 1, IAdd, IStLoc 12
    , IBr (Label "idm-loop")
    , ILabel (Label "idm-done")
    , ILdLoc 9, ILdLoc 26, ILdLoc 7, ILdLoc 27, ILdLoc 8
    , ICall idAddSite, IStLoc 32
    , ILdLoc 9, ILdcI4 0, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 9, ILdcI4 1, ILdElem ElemU4, IConv ConvU8
    , ILdcI4 32, IShl, IOr, IStLoc 31
    , ILdLoc 32, ILdcI4 0, IClt, IBrFalse (Label "idm-pos")
    , ILdLoc 31, INeg, IStLoc 31
    , ILabel (Label "idm-pos")
    , ILdLoc 23, ILdcI4 0, ICeq, IBrFalse (Label "idm-good")
    , ILdcI8 (-1), IRet
    , ILabel (Label "idm-good")
    , ILdLoc 31, IRet
    ]

divmodNative :: String
divmodNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 2000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 2000 1)"
  , ""
  , "signedAround :: Int -> Int -> Int -> Integer"
  , "signedAround seed i k ="
  , "  let mag = 2 ^ k :: Integer"
  , "      span = 2 * mag + 1"
  , "      v = (fromIntegral seed * 1103515245 + fromIntegral i * 12345)"
  , "        `mod` span"
  , "  in v - mag"
  , ""
  , "pairAt :: Int -> Int -> Int -> (Integer, Integer)"
  , "pairAt seed i bits ="
  , "  ( signedAround seed i k"
  , "  , let d = signedAround (seed + 7) (i * 3 + 1) k"
  , "    in if d == 0 then 1 else d"
  , "  )"
  , "  where"
  , "    k = 1 + ((seed + i) `mod` bits)"
  , ""
  , "checkPair :: (Integer, Integer) -> (Integer, Integer)"
  , "checkPair (n, d)"
  , "  | q * d + r /= n = error \"integer-divmod: quotRem failed\""
  , "  | q2 * d + m /= n = error \"integer-divmod: divMod failed\""
  , "  | abs m >= abs d || (m /= 0 && signum m /= signum d) ="
  , "      error \"integer-divmod: divMod law failed\""
  , "  | abs r >= abs d || (r /= 0 && signum r /= signum n) ="
  , "      error \"integer-divmod: quotRem law failed\""
  , "  | otherwise = (q + q2, r + m)"
  , "  where"
  , "    (q, r) = n `quotRem` d"
  , "    (q2, m) = n `divMod` d"
  , ""
  , "kernel :: Int -> Int -> Integer"
  , "kernel pairs seed = go (0, 0) 0"
  , "  where"
  , "    go (x, y) i"
  , "      | i >= pairs = x + y"
  , "      | otherwise ="
  , "          let (dq, dr) = checkPair (pairAt seed i 256)"
  , "          in go (x + dq, y + dr) (i + 1)"
  ]

divmodKernel :: RealKernel
divmodKernel =
  mkKernel "integer-divmod" "default" "live-integer-divmod-default"
    "-26999291015155\n"
    [ idTrimMethod, idShlMethod, idShrMethod, idNormMethod, idDivMethod
    , idCmpMethod, idSubMethod, idAddMethod, idCopyMethod, idPowMethod
    , idMagMethod, idChkMethod, idivRunMethod
    ] [] divmodNative

-- ---------------------------------------------------------------------------
-- bytearray-compare-copy: managed uint8 arrays, exact fills and plants.
-- ---------------------------------------------------------------------------

-- | Call sites for the shared byte helpers.
bbFillSite, bbCmpSite, bbSumSite, bbCopySite :: CallSite
bbFillSite = localSite "BBFill" TVoid [TSzArray TUInt8, TInt32]
bbCmpSite = localSite "BBCompare" TInt32
  [TSzArray TUInt8, TSzArray TUInt8, TInt32]
bbSumSite = localSite "BBChecksum" TInt64 [TSzArray TUInt8, TInt32]
bbCopySite = localSite "BBCopy" TVoid
  [TSzArray TUInt8, TSzArray TUInt8, TInt32]

-- | @BBFill(arr, seed)@: @arr[i] = (i + seed) mod 251@.
-- Locals: @i@ (0), @n@ (1) int32.
bbFillMethod :: CilMethod
bbFillMethod =
  staticMethod "BBFill" TVoid [("arr", TSzArray TUInt8), ("seed", TInt32)]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 0, ILdLen, IConv ConvI4, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "bbf-loop")
    , ILdLoc 0, ILdLoc 1, IClt, IBrFalse (Label "bbf-done")
    , ILdArg 0, ILdLoc 0, ILdLoc 0, ILdArg 1, IAdd
    , ILdcI4 251, IRem, IStElem ElemU1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "bbf-loop")
    , ILabel (Label "bbf-done")
    , IRet
    ]

-- | @BBCompare(a, b, n) -> int32@: sign of the first differing byte.
-- Locals: @i@ (0), @d@ (1) int32.
bbCmpMethod :: CilMethod
bbCmpMethod =
  staticMethod "BBCompare" TInt32
    [ ("a", TSzArray TUInt8)
    , ("b", TSzArray TUInt8)
    , ("n", TInt32)
    ]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "bbc-loop")
    , ILdLoc 0, ILdArg 2, IClt, IBrFalse (Label "bbc-zero")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1
    , ILdArg 1, ILdLoc 0, ILdElem ElemU1, ISub, IStLoc 1
    , ILdLoc 1, ILdcI4 0, ICeq, IBrTrue (Label "bbc-next")
    , ILdLoc 1, ILdcI4 0, ICgt, IBrTrue (Label "bbc-pos")
    , ILdcI4 (-1), IRet
    , ILabel (Label "bbc-pos")
    , ILdcI4 1, IRet
    , ILabel (Label "bbc-next")
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "bbc-loop")
    , ILabel (Label "bbc-zero")
    , ILdcI4 0, IRet
    ]

-- | @BBChecksum(arr, n) -> int64@: byte sum.
-- Locals: @acc@ (0, int64), @i@ (1, int32).
bbSumMethod :: CilMethod
bbSumMethod =
  staticMethod "BBChecksum" TInt64 [("arr", TSzArray TUInt8), ("n", TInt32)]
    [CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdcI8 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "bbs-loop")
    , ILdLoc 1, ILdArg 1, IClt, IBrFalse (Label "bbs-done")
    , ILdLoc 0, ILdArg 0, ILdLoc 1, ILdElem ElemU1
    , IConv ConvI8, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "bbs-loop")
    , ILabel (Label "bbs-done")
    , ILdLoc 0, IRet
    ]

-- | @BBCopy(dst, src, n)@: bulk copy. Locals: @i@ (0, int32).
bbCopyMethod :: CilMethod
bbCopyMethod =
  staticMethod "BBCopy" TVoid
    [ ("dst", TSzArray TUInt8)
    , ("src", TSzArray TUInt8)
    , ("n", TInt32)
    ]
    [CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "bbd-loop")
    , ILdLoc 0, ILdArg 2, IClt, IBrFalse (Label "bbd-done")
    , ILdArg 0, ILdLoc 0, ILdArg 1, ILdLoc 0, ILdElem ElemU1, IStElem ElemU1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "bbd-loop")
    , ILabel (Label "bbd-done")
    , IRet
    ]

bbHelpers :: [CilMethod]
bbHelpers = [bbFillMethod, bbCmpMethod, bbSumMethod, bbCopyMethod]

-- | Shared per-round frame: fresh buffers, canonical fills.
-- Locals: @a@ (0), @b@ (1) uint8 arrays; @acc@ (2), @chk@ (3) int64;
-- @sgn@ (4), @r@ (5) int32.
bbRunMethod :: Bool -> Bool -> CilMethod
bbRunMethod plantFirst plantLast =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TUInt8) False, CilLocal (TSzArray TUInt8) False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    ]
    (appendB3
      [ [ ILdcI8 0, IStLoc 2
        , ILdcI4 0, IStLoc 5
        , ILabel (Label "bbr-loop")
        , ILdLoc 5, ILdcI4 16, IClt, IBrFalse (Label "bbr-done")
        , ILdcI4 262144, INewArr TUInt8, IStLoc 0
        , ILdcI4 262144, INewArr TUInt8, IStLoc 1
        , ILdLoc 0, ILdcI4 1, ILdLoc 5, IAdd, ICall bbFillSite
        , ILdLoc 1, ILdcI4 1, ILdLoc 5, IAdd, ICall bbFillSite
        ]
      , plant
      , [ ILdLoc 0, ILdLoc 1, ILdcI4 262144, ICall bbCmpSite, IStLoc 4 ]
      , sumCall
      , [ ILdLoc 2, ILdLoc 4, IConv ConvI8, ILdLoc 3, IAdd, IAdd, IStLoc 2
        , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
        , IBr (Label "bbr-loop")
        , ILabel (Label "bbr-done")
        , ILdLoc 2, IRet
        ]
      ]
    )
  where
    plant
      | plantFirst =
          [ ILdLoc 1, ILdcI4 0, ILdcI4 2, ILdLoc 5, IAdd
          , ILdcI4 251, IRem, IStElem ElemU1
          ]
      | plantLast =
          [ ILdLoc 1, ILdcI4 262143, ILdcI4 2, ILdLoc 5, IAdd
          , ILdcI4 251, IRem, IStElem ElemU1
          ]
      | otherwise = []
    sumCall
      | plantFirst || plantLast =
          [ ILdLoc 1, ILdcI4 262144, ICall bbSumSite, IStLoc 3 ]
      | otherwise =
          [ ILdLoc 0, ILdcI4 262144, ICall bbSumSite, IStLoc 3 ]

-- | @copy@ variant: fresh destination per round, no comparison.
-- Locals: @src@ (0), @dst@ (1) uint8 arrays; @acc@ (2), @chk@ (3)
-- int64; @r@ (4) int32.
bbCopyRunMethod :: CilMethod
bbCopyRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TUInt8) False, CilLocal (TSzArray TUInt8) False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False
    ]
    [ ILdcI8 0, IStLoc 2
    , ILdcI4 0, IStLoc 4
    , ILabel (Label "bbw-loop")
    , ILdLoc 4, ILdcI4 16, IClt, IBrFalse (Label "bbw-done")
    , ILdcI4 262144, INewArr TUInt8, IStLoc 0
    , ILdcI4 262144, INewArr TUInt8, IStLoc 1
    , ILdLoc 0, ILdcI4 1, ILdLoc 4, IAdd, ICall bbFillSite
    , ILdLoc 1, ILdLoc 0, ILdcI4 262144, ICall bbCopySite
    , ILdLoc 1, ILdcI4 262144, ICall bbSumSite, IStLoc 3
    , ILdLoc 2, ILdLoc 3, IAdd, IStLoc 2
    , ILdLoc 4, ILdcI4 1, IAdd, IStLoc 4
    , IBr (Label "bbw-loop")
    , ILabel (Label "bbw-done")
    , ILdLoc 2, IRet
    ]

bbNative :: Bool -> Bool -> Bool -> String
bbNative plantFirst plantLast isCopy = unlines
  ( [ "run :: Int64"
    , "run = fromIntegral (kernel 262144 16 1)"
    , ""
    , "printOracle :: IO ()"
    , "printOracle = print (kernel 262144 16 1)"
    , ""
    , "-- strict buffers: (index + seed) mod 251 fills, memcmp compare,"
    , "-- foldl' checksums, real copy (see roundOp below)."
    , "mkBufAt :: Int -> Int -> Int -> BS.ByteString"
    , "mkBufAt bytes fs pos = fst (BS.unfoldrN bytes step 0)"
    , "  where"
    , "    step i"
    , "      | i >= bytes = Nothing"
    , "      | i == pos = Just (fromIntegral ((fs + 1) `mod` 251), i + 1)"
    , "      | otherwise = Just (fromIntegral ((i + fs) `mod` 251), i + 1)"
    , ""
    , "cmpBuf :: BS.ByteString -> BS.ByteString -> Int"
    , "cmpBuf a b = case compare a b of"
    , "  LT -> -1"
    , "  EQ -> 0"
    , "  _ -> 1"
    , ""
    , "chkBuf :: BS.ByteString -> Int"
    , "chkBuf = BS.foldl' (\\acc w -> acc + fromIntegral w) 0"
    , ""
    ] ++ roundLines ++
    [ ""
    , "kernel :: Int -> Int -> Int -> Int"
    , "kernel bytes rounds seed = go 0 0"
    , "  where"
    , "    go r2 acc"
    , "      | r2 >= rounds = acc"
    , "      | otherwise ="
    , "          let (sgn, chk) = roundOp bytes (seed + r2)"
    , "          in go (r2 + 1) (acc + sgn + chk)"
    ]
  )
  where
    roundLines
      | isCopy =
          [ "roundOp :: Int -> Int -> (Int, Int)"
          , "roundOp bytes fs = (0, chkBuf dst)"
          , "  where"
          , "    src = mkBufAt bytes fs (-1)"
          , "    dst = BS.copy src"
          ]
      | plantFirst =
          [ "roundOp :: Int -> Int -> (Int, Int)"
          , "roundOp bytes fs = (cmpBuf fa fb, chkBuf fb)"
          , "  where"
          , "    fa = mkBufAt bytes fs (-1)"
          , "    fb = mkBufAt bytes fs 0"
          ]
      | plantLast =
          [ "roundOp :: Int -> Int -> (Int, Int)"
          , "roundOp bytes fs = (cmpBuf fa fb, chkBuf fb)"
          , "  where"
          , "    fa = mkBufAt bytes fs (-1)"
          , "    fb = mkBufAt bytes fs (bytes - 1)"
          ]
      | otherwise =
          [ "roundOp :: Int -> Int -> (Int, Int)"
          , "roundOp bytes fs = (cmpBuf fa fb, chkBuf fa)"
          , "  where"
          , "    fa = mkBufAt bytes fs (-1)"
          , "    fb = mkBufAt bytes fs (-1)"
          ]

bbEqKernel, bbFirstKernel, bbLastKernel, bbCopyKernel :: RealKernel
bbEqKernel =
  mkKernel "bytearray-compare-copy" "eq" "live-bytearray-compare-copy-eq"
    "524180800\n"
    (snocB3 bbHelpers (bbRunMethod False False)) [] (bbNative False False False)
bbFirstKernel =
  mkKernel "bytearray-compare-copy" "first-diff"
    "live-bytearray-compare-copy-first-diff" "524180800\n"
    (snocB3 bbHelpers (bbRunMethod True False)) [] (bbNative True False False)
bbLastKernel =
  mkKernel "bytearray-compare-copy" "last-diff"
    "live-bytearray-compare-copy-last-diff" "524179248\n"
    (snocB3 bbHelpers (bbRunMethod False True)) [] (bbNative False True False)
bbCopyKernel =
  mkKernel "bytearray-compare-copy" "copy" "live-bytearray-compare-copy-copy"
    "524180800\n"
    (snocB3 bbHelpers bbCopyRunMethod) [] (bbNative False False True)

-- ---------------------------------------------------------------------------
-- addr-scan-copy/default: pattern fill, bulk copy, checksum read-back.
-- ---------------------------------------------------------------------------

-- | @ASFill(dst, seed, n)@: @dst[i] = (i * 31 + seed) mod 251@.
-- Locals: @i@ (0, int32).
asFillMethod :: CilMethod
asFillMethod =
  staticMethod "ASFill" TVoid
    [ ("dst", TSzArray TUInt8)
    , ("seed", TInt32)
    , ("n", TInt32)
    ]
    [CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "asf-loop")
    , ILdLoc 0, ILdArg 2, IClt, IBrFalse (Label "asf-done")
    , ILdArg 0, ILdLoc 0, ILdLoc 0, ILdcI4 31, IMul, ILdArg 1, IAdd
    , ILdcI4 251, IRem, IStElem ElemU1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "asf-loop")
    , ILabel (Label "asf-done")
    , IRet
    ]

asFillSite :: CallSite
asFillSite = localSite "ASFill" TVoid [TSzArray TUInt8, TInt32, TInt32]

-- | @Run@: @k = 16 .. 1@ with the suite's @rounds@-as-seed quirk
-- (@fillSeed = 17 + k@). Locals: @src@ (0), @dst@ (1) uint8 arrays;
-- @acc@ (2), @chk@ (3) int64; @k@ (4) int32.
asRunMethod :: CilMethod
asRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TUInt8) False, CilLocal (TSzArray TUInt8) False
    , CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False
    ]
    [ ILdcI8 0, IStLoc 2
    , ILdcI4 16, IStLoc 4
    , ILabel (Label "asr-loop")
    , ILdLoc 4, ILdcI4 0, IBle (Label "asr-done")
    , ILdcI4 262144, INewArr TUInt8, IStLoc 0
    , ILdcI4 262144, INewArr TUInt8, IStLoc 1
    , ILdLoc 0, ILdcI4 17, ILdLoc 4, IAdd, ILdcI4 262144
    , ICall asFillSite
    , ILdLoc 1, ILdLoc 0, ILdcI4 262144, ICall bbCopySite
    , ILdLoc 1, ILdcI4 262144, ICall bbSumSite, IStLoc 3
    , ILdLoc 2, ILdLoc 3, IAdd, IStLoc 2
    , ILdLoc 4, ILdcI4 1, ISub, IStLoc 4
    , IBr (Label "asr-loop")
    , ILabel (Label "asr-done")
    , ILdLoc 2, IRet
    ]

asNative :: String
asNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 262144 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 262144 1)"
  , ""
  , "mkBuf :: Int -> Int -> Array Int Int"
  , "mkBuf bytes fs ="
  , "  listArray (0, bytes - 1) [(i * 31 + fs) `mod` 251 | i <- [0 .. bytes - 1]]"
  , ""
  , "chkBuf :: Array Int Int -> Int"
  , "chkBuf a = foldl' (+) 0 (elems a)"
  , ""
  , "kernel :: Int -> Int -> Int"
  , "kernel bytes seed = go 16 0"
  , "  where"
  , "    go k acc"
  , "      | k <= 0 = acc"
  , "      | otherwise = go (k - 1) (acc + chkBuf dst)"
  , "      where"
  , "        src = mkBuf bytes (17 + k)"
  , "        dst = listArray (0, bytes - 1) (elems src)"
  ]

asKernel :: RealKernel
asKernel =
  mkKernel "addr-scan-copy" "default" "live-addr-scan-copy-default"
    "524286095\n"
    (appendB3 [bbHelpers, [asFillMethod, asRunMethod]]) [] asNative

-- ---------------------------------------------------------------------------
-- bignum-arith-show/arith: 32 rounds modulo 2^4096 - 159 over u32 limbs.
-- ---------------------------------------------------------------------------

-- | Generation-time constant splitting for the 79-bit term products.
bnC1Lo, bnC1Hi, bnK2Lo, bnK2Hi :: Int64
bnC1Lo = fromIntegral (lcgMul `mod` 4294967296)
bnC1Hi = fromIntegral (lcgMul `div` 4294967296)
bnK2Lo = fromIntegral (lcgAdd `mod` 4294967296)
bnK2Hi = fromIntegral (lcgAdd `div` 4294967296)

bnTermSite, bnAddSite :: CallSite
bnTermSite = localSite "BNBuildTerm" TVoid
  [TSzArray TInt32, TInt64, TInt64, TInt64]
bnAddSite = localSite "BNAdd3" TVoid [TSzArray TInt32, TSzArray TInt32]

-- | @BNBuildTerm(t, a, clo, chi)@: @t = a * (chi * 2^32 + clo)@ as 3
-- limbs (@a >= 0@, product below 2^81).
-- Locals: @p1@ (0), @p2@ (1), @s@ (2) int64.
bnTermMethod :: CilMethod
bnTermMethod =
  staticMethod "BNBuildTerm" TVoid
    [ ("t", TSzArray TInt32)
    , ("a", TInt64)
    , ("clo", TInt64)
    , ("chi", TInt64)
    ]
    [CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False]
    [ ILdArg 1, ILdArg 2, IMul, IStLoc 0
    , ILdArg 1, ILdArg 3, IMul, IStLoc 1
    , ILdArg 0, ILdcI4 0, ILdLoc 0, ILdcI8 4294967295, IAnd
    , IConv ConvU4, IStElem ElemI4
    , ILdLoc 0, ILdcI4 32, IShrUn
    , ILdLoc 1, ILdcI8 4294967295, IAnd, IAdd, IStLoc 2
    , ILdArg 0, ILdcI4 1, ILdLoc 2, ILdcI8 4294967295, IAnd
    , IConv ConvU4, IStElem ElemI4
    , ILdArg 0, ILdcI4 2, ILdLoc 1, ILdcI4 32, IShrUn
    , ILdLoc 2, ILdcI4 32, IShrUn, IAdd
    , IConv ConvU4, IStElem ElemI4
    , IRet
    ]

-- | @BNAdd3(d, s)@: 3-limb add in place.
-- Locals: @j@ (0, int32), @c@ (1), @v@ (2) int64.
bnAddMethod :: CilMethod
bnAddMethod =
  staticMethod "BNAdd3" TVoid
    [("d", TSzArray TInt32), ("s", TSzArray TInt32)]
    [ CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    ]
    [ ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "bn3-loop")
    , ILdLoc 0, ILdcI4 3, IClt, IBrFalse (Label "bn3-done")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
    , ILdArg 1, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
    , IAdd, ILdLoc 1, IAdd, IStLoc 2
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
    , ILdLoc 2, ILdcI4 32, IShrUn, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "bn3-loop")
    , ILabel (Label "bn3-done")
    , IRet
    ]

-- | @Run@: 32 rounds of multiply-reduce over 128 limbs.
-- Locals: @r@ (0), @i@ (1), @j@ (2) int32; @c@ (3), @v@ (4), @h@ (5),
-- @res@ (6), @tt@ (12), @s2@ (14) int64; @kk@ (13) int32; @acc@ (7),
-- @x@ (8), @y@ (9), @t@ (10) int32 arrays; @p@ (11) int64 array;
-- @modA@ (15) int32 array.
bnRunMethod :: CilMethod
bnRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt64) False
    , CilLocal TInt64 False, CilLocal TInt32 False, CilLocal TInt64 False
    , CilLocal (TSzArray TInt32) False
    ]
    [ ILdcI4 128, INewArr TInt32, IStLoc 7
    , ILdcI4 128, INewArr TInt32, IStLoc 15
    , ILdLoc 15, ILdcI4 0, ILdcI8 4294967137, IConv ConvU4, IStElem ElemI4
    , ILdcI4 1, IStLoc 2
    , ILabel (Label "bnm-init")
    , ILdLoc 2, ILdcI4 128, IClt, IBrFalse (Label "bnm-rdy")
    , ILdLoc 15, ILdLoc 2, ILdcI4 (-1), IStElem ElemI4
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bnm-init")
    , ILabel (Label "bnm-rdy")
    , ILdcI4 3, INewArr TInt32, IStLoc 8
    , ILdcI4 3, INewArr TInt32, IStLoc 9
    , ILdcI4 3, INewArr TInt32, IStLoc 10
    , ILdcI4 7, INewArr TInt64, IStLoc 11
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "bnr-loop")
    , ILdLoc 0, ILdcI4 32, IClt, IBrFalse (Label "bnr-done")
    , ILdLoc 8, ILdcI4 0, ILdcI4 0, IStElem ElemI4
    , ILdLoc 8, ILdcI4 1, ILdcI4 0, IStElem ElemI4
    , ILdLoc 8, ILdcI4 2, ILdcI4 0, IStElem ElemI4
    , ILdLoc 9, ILdcI4 0, ILdcI4 0, IStElem ElemI4
    , ILdLoc 9, ILdcI4 1, ILdcI4 0, IStElem ElemI4
    , ILdLoc 9, ILdcI4 2, ILdcI4 0, IStElem ElemI4
    , ILdLoc 10, ILdcI8 2, ILdcI8 bnC1Lo, ILdcI8 bnC1Hi, ICall bnTermSite
    , ILdLoc 8, ILdLoc 10, ICall bnAddSite
    , ILdLoc 10, ILdLoc 0, IConv ConvI8, ILdcI8 bnK2Lo, ILdcI8 bnK2Hi
    , ICall bnTermSite
    , ILdLoc 8, ILdLoc 10, ICall bnAddSite
    , ILdLoc 10, ILdcI4 0, ILdcI4 2135587861, IStElem ElemI4
    , ILdLoc 10, ILdcI4 1, ILdcI8 2654435769, IConv ConvU4, IStElem ElemI4
    , ILdLoc 10, ILdcI4 2, ILdcI4 0, IStElem ElemI4
    , ILdLoc 8, ILdLoc 10, ICall bnAddSite
    , ILdLoc 10, ILdcI8 104731, ILdcI8 bnC1Lo, ILdcI8 bnC1Hi
    , ICall bnTermSite
    , ILdLoc 9, ILdLoc 10, ICall bnAddSite
    , ILdLoc 10, ILdLoc 0, ILdcI4 1, IAdd, IConv ConvI8
    , ILdcI8 bnK2Lo, ILdcI8 bnK2Hi, ICall bnTermSite
    , ILdLoc 9, ILdLoc 10, ICall bnAddSite
    , ILdLoc 10, ILdcI4 0, ILdcI4 2135587861, IStElem ElemI4
    , ILdLoc 10, ILdcI4 1, ILdcI8 2654435769, IConv ConvU4, IStElem ElemI4
    , ILdLoc 10, ILdcI4 2, ILdcI4 0, IStElem ElemI4
    , ILdLoc 9, ILdLoc 10, ICall bnAddSite
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bnp-zero")
    , ILdLoc 2, ILdcI4 7, IClt, IBrFalse (Label "bnp-rdy")
    , ILdLoc 11, ILdLoc 2, ILdcI8 0, IStElem ElemI8
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bnp-zero")
    , ILabel (Label "bnp-rdy")
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "bnm-iloop")
    , ILdLoc 1, ILdcI4 3, IClt, IBrFalse (Label "bnm-inext")
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bnm-jloop")
    , ILdLoc 2, ILdcI4 3, IClt, IBrFalse (Label "bnm-jnext")
    , ILdLoc 8, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 9, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , IMul, IStLoc 12
    , ILdLoc 1, ILdLoc 2, IAdd, IStLoc 13
    , ILdLoc 11, ILdLoc 13, ILdElem ElemI8
    , ILdLoc 12, ILdcI8 4294967295, IAnd, IAdd, IStLoc 4
    , ILdLoc 4, ILdLoc 12, ILdcI8 4294967295, IAnd, ICltUn, IConv ConvI8
    , ILdLoc 4, ILdcI4 32, IShrUn, IAdd, IStLoc 3
    , ILdLoc 11, ILdLoc 13, ILdLoc 4, ILdcI8 4294967295, IAnd
    , IStElem ElemI8
    , ILdLoc 3, ILdLoc 12, ILdcI4 32, IShrUn, IAdd, IStLoc 4
    , ILdLoc 11, ILdLoc 13, ILdcI4 1, IAdd, ILdElem ElemI8
    , ILdLoc 4, IAdd, IStLoc 14
    , ILdLoc 14, ILdLoc 4, ICltUn, IConv ConvI8
    , ILdLoc 14, ILdcI4 32, IShrUn, IAdd, IStLoc 3
    , ILdLoc 11, ILdLoc 13, ILdcI4 1, IAdd
    , ILdLoc 14, ILdcI8 4294967295, IAnd, IStElem ElemI8
    , ILdLoc 11, ILdLoc 13, ILdcI4 2, IAdd
    , ILdLoc 11, ILdLoc 13, ILdcI4 2, IAdd, ILdElem ElemI8
    , ILdLoc 3, IAdd, IStElem ElemI8
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bnm-jloop")
    , ILabel (Label "bnm-jnext")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "bnm-iloop")
    , ILabel (Label "bnm-inext")
    , ILdcI8 0, IStLoc 3
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bna-add")
    , ILdLoc 2, ILdcI4 7, IClt, IBrFalse (Label "bna-carry")
    , ILdLoc 7, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 11, ILdLoc 2, ILdElem ElemI8, ILdcI8 4294967295, IAnd
    , IAdd, ILdLoc 3, IAdd, IStLoc 4
    , ILdLoc 7, ILdLoc 2, ILdLoc 4, IConv ConvU4, IStElem ElemI4
    , ILdLoc 4, ILdcI4 32, IShrUn, IStLoc 3
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bna-add")
    , ILabel (Label "bna-carry")
    , ILdcI4 7, IStLoc 2
    , ILabel (Label "bna-prop")
    , ILdLoc 2, ILdcI4 128, IClt, IBrFalse (Label "bna-red")
    , ILdLoc 7, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 3, IAdd, IStLoc 4
    , ILdLoc 7, ILdLoc 2, ILdLoc 4, IConv ConvU4, IStElem ElemI4
    , ILdLoc 4, ILdcI4 32, IShrUn, IStLoc 3
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bna-prop")
    , ILabel (Label "bna-red")
    , ILdLoc 3, IStLoc 5
    , ILdLoc 5, ILdcI8 159, IMul, IStLoc 3
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bna-mul")
    , ILdLoc 2, ILdcI4 128, IClt, IBrFalse (Label "bna-sub")
    , ILdLoc 7, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 3, IAdd, IStLoc 4
    , ILdLoc 7, ILdLoc 2, ILdLoc 4, IConv ConvU4, IStElem ElemI4
    , ILdLoc 4, ILdcI4 32, IShrUn, IStLoc 3
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bna-mul")
    , ILabel (Label "bna-sub")
    , ILdcI8 0, IStLoc 3
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bna-sloop")
    , ILdLoc 2, ILdcI4 128, IClt, IBrFalse (Label "bna-back")
    , ILdLoc 15, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 3, IAdd, IStLoc 4
    , ILdLoc 7, ILdLoc 2, ILdElem ElemU4, IConv ConvU8, IStLoc 12
    , ILdLoc 7, ILdLoc 2, ILdLoc 12, ILdLoc 4, ISub
    , IConv ConvU4, IStElem ElemI4
    , ILdLoc 12, ILdLoc 4, ICltUn, IConv ConvI8, IStLoc 3
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bna-sloop")
    , ILabel (Label "bna-back")
    , ILdLoc 3, ILdcI8 0, ICeq, IBrTrue (Label "bna-next")
    , ILdcI8 0, IStLoc 3
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bna-aloop")
    , ILdLoc 2, ILdcI4 128, IClt, IBrFalse (Label "bna-next")
    , ILdLoc 7, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , ILdLoc 15, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , IAdd, ILdLoc 3, IAdd, IStLoc 4
    , ILdLoc 7, ILdLoc 2, ILdLoc 4, IConv ConvU4, IStElem ElemI4
    , ILdLoc 4, ILdcI4 32, IShrUn, IStLoc 3
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bna-aloop")
    , ILabel (Label "bna-next")
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "bnr-loop")
    , ILabel (Label "bnr-done")
    , ILdcI8 0, IStLoc 6
    , ILdcI4 127, IStLoc 2
    , ILabel (Label "bnf-loop")
    , ILdLoc 2, ILdcI4 0, IClt, IBrTrue (Label "bnf-done")
    , ILdLoc 6, ILdcI4 32, IShl
    , ILdLoc 7, ILdLoc 2, ILdElem ElemU4, IConv ConvU8
    , IAdd, ILdcI8 2147483647, IRem, IStLoc 6
    , ILdLoc 2, ILdcI4 1, ISub, IStLoc 2
    , IBr (Label "bnf-loop")
    , ILabel (Label "bnf-done")
    , ILdLoc 6, IRet
    ]

bnNative :: String
bnNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (arithKernel 4096 32 1 `mod` 2147483647)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "limb :: Int -> Int -> Integer"
  , "limb seed r ="
  , "  fromIntegral (abs seed + 1) * 6364136223846793005"
  , "    + fromIntegral r * 1442695040888963407"
  , "    + 0x9E3779B97F4A7C15"
  , ""
  , "arithKernel :: Int -> Int -> Int -> Integer"
  , "arithKernel bits rounds seed = go 0 0"
  , "  where"
  , "    modulus = 2 ^ bits - 159"
  , "    go acc r"
  , "      | r >= rounds = acc"
  , "      | otherwise = go ((acc + x * y) `mod` modulus) (r + 1)"
  , "      where"
  , "        x = limb seed r `mod` modulus"
  , "        y = limb (seed + 104729) (r + 1) `mod` modulus"
  ]

bnKernel :: RealKernel
bnKernel =
  mkKernel "bignum-arith-show" "arith" "live-bignum-arith-show-arith"
    "845735325\n"
    [bnTermMethod, bnAddMethod, bnRunMethod] [] bnNative

-- ---------------------------------------------------------------------------
-- Corpus.
-- ---------------------------------------------------------------------------

-- | The 10 Tier-2 kernels in 'ClrLiveBenchCorpus' campaign order:
-- word-bitops direct\/wrapper, carry-overflow, integer-divmod, the four
-- bytearray-compare-copy variants, addr-scan-copy, bignum-arith-show.
tier2Kernels :: [RealKernel]
tier2Kernels =
  [ wordDirectKernel
  , wordWrapperKernel
  , carryKernel
  , divmodKernel
  , bbEqKernel
  , bbFirstKernel
  , bbLastKernel
  , bbCopyKernel
  , asKernel
  , bnKernel
  ]
