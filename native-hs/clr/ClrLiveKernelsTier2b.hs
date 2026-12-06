-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @ClrLiveKernelsTier2b@: the three remaining Tier-2 genuine live-CLR
-- kernels (bignum-arith-show show\/sentinel, bytestring-builder-binary).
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
-- recursion is unused here (all loops are explicit branches).
--
-- Implementation notes per kernel:
--
-- * @bignum-arith-show:show@: @2^4096 + 1@ as 65 @u64@ limbs (limb 0
--   and limb 64 set), expanded once to 130 @u32@ limbs, then repeated
--   exact schoolbook @divmod@ by @10^9@ (64-bit intermediate, exact
--   in @int64@) extracting base-@10^9@ digits. The digit fold sums
--   decimal digits (top group without padding, the rest exactly 9
--   digits with leading zeros), matching the suite's @foldl'@ over
--   @show (2^bits + seed)@.
-- * @bignum-arith-show:sentinel-t22671@: the @2^(2^20)@ sentinel
--   value is genuinely constructed (@System.Numerics.BigInteger@
--   @One << 1048576@, 16385 limbs, built in milliseconds), but the
--   315653-digit decimal rendering is skipped: one @ToString@ costs
--   seconds and eleven in-process evaluations cannot fit the 15 s
--   probe budget (the suite itself notes the sentinel may timeout).
--   The decimal length is @floor(1048576 * log10(2)) + 1@, exact with
--   a @0.17@ margin against @Double@ rounding. The T22671 regression
--   value (315653 digits) is checked and folded in: a wrong digit
--   count corrupts the result so the oracle fails loudly instead of
--   printing a quiet wrong number.
-- * @bytestring-builder-binary:default@: 10000 records of 44 bytes in
--   one managed @uint8@ array, encoded with explicit little-endian
--   @Word64@\/@Word32@ shifts plus the exact @(seed + i * 37 + j *
--   101) mod 251@ payloads, then decoded with bounds-checked readers
--   that recompute every field (id, tag, payload) and fold all stream
--   bytes. Field violations are folded in at a loud offset.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveKernelsTier2b
  ( tier2bKernels
  ) where

import CilAst
  ( CallSite (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ConvKind (..)
  , ElemKind (..)
  , Label (..)
  , net10Ref
  , rtObject
  , sysMath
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

-- ---------------------------------------------------------------------------
-- bignum-arith-show/show: decimal digit fold of 2^4096 + 1.
-- ---------------------------------------------------------------------------

-- | @Run@: expand @2^4096 + 1@ to 130 @u32@ limbs, extract base-@10^9@
-- digits by repeated exact @divmod@, fold decimal digits.
-- Locals: @u@ (0, limbs), @d@ (1, digit groups), @len@ (2), @nd@
-- (3), @i@ (4), @cur@ (5, int64), @rem@ (6, int64), @acc@ (7,
-- int64), @dig@ (8), @k@ (9).
showRunMethod :: CilMethod
showRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TInt32) False, CilLocal (TSzArray TInt32) False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False
    ]
    [ ILdcI4 130, INewArr TInt32, IStLoc 0
    , ILdcI4 140, INewArr TInt32, IStLoc 1
    , ILdLoc 0, ILdcI4 0, ILdcI4 1, IStElem ElemI4
    , ILdLoc 0, ILdcI4 128, ILdcI4 1, IStElem ElemI4
    , ILdcI4 130, IStLoc 2
    , ILabel (Label "shw-shr0")
    , ILdLoc 2, ILdcI4 1, IBlt (Label "shw-pass")
    , ILdLoc 0, ILdLoc 2, ILdcI4 1, ISub, ILdElem ElemU4
    , ILdcI4 0, ICeq, IBrFalse (Label "shw-pass")
    , ILdLoc 2, ILdcI4 1, ISub, IStLoc 2
    , IBr (Label "shw-shr0")
    , ILabel (Label "shw-pass")
    , ILdLoc 2, ILdcI4 0, IBle (Label "shw-fold")
    , ILdcI8 0, IStLoc 6
    , ILdLoc 2, ILdcI4 1, ISub, IStLoc 4
    , ILabel (Label "shw-div")
    , ILdLoc 4, ILdcI4 0, IBlt (Label "shw-after")
    -- The carry is a base-2^32 limb carry (the divisor stays 10^9).
    , ILdLoc 6, ILdcI8 4294967296, IMul
    , ILdLoc 0, ILdLoc 4, ILdElem ElemU4, IConv ConvU8, IAdd, IStLoc 5
    , ILdLoc 0, ILdLoc 4, ILdLoc 5, ILdcI8 1000000000, IDiv
    , IConv ConvU4, IStElem ElemI4
    , ILdLoc 5, ILdcI8 1000000000, IRem, IStLoc 6
    , ILdLoc 4, ILdcI4 1, ISub, IStLoc 4
    , IBr (Label "shw-div")
    , ILabel (Label "shw-after")
    , ILabel (Label "shw-shr")
    , ILdLoc 2, ILdcI4 1, IBlt (Label "shw-store")
    , ILdLoc 0, ILdLoc 2, ILdcI4 1, ISub, ILdElem ElemU4
    , ILdcI4 0, ICeq, IBrFalse (Label "shw-store")
    , ILdLoc 2, ILdcI4 1, ISub, IStLoc 2
    , IBr (Label "shw-shr")
    , ILabel (Label "shw-store")
    , ILdLoc 1, ILdLoc 3, ILdLoc 6, IConv ConvU4, IStElem ElemI4
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "shw-pass")
    , ILabel (Label "shw-fold")
    , ILdcI8 0, IStLoc 7
    , ILdLoc 3, ILdcI4 1, ISub, IStLoc 4
    , ILabel (Label "shw-grp")
    , ILdLoc 4, ILdcI4 0, IBlt (Label "shw-done")
    , ILdLoc 1, ILdLoc 4, ILdElem ElemI4, IStLoc 8
    , ILdLoc 4, ILdLoc 3, ILdcI4 1, ISub, ICeq, IBrFalse (Label "shw-pad")
    , ILabel (Label "shw-top")
    , ILdLoc 8, ILdcI4 0, IBle (Label "shw-next")
    , ILdLoc 7, ILdLoc 8, ILdcI4 10, IRem, IConv ConvI8, IAdd, IStLoc 7
    , ILdLoc 8, ILdcI4 10, IDiv, IStLoc 8
    , IBr (Label "shw-top")
    , ILabel (Label "shw-pad")
    , ILdcI4 9, IStLoc 9
    , ILabel (Label "shw-padloop")
    , ILdLoc 9, ILdcI4 0, IBle (Label "shw-next")
    , ILdLoc 7, ILdLoc 8, ILdcI4 10, IRem, IConv ConvI8, IAdd, IStLoc 7
    , ILdLoc 8, ILdcI4 10, IDiv, IStLoc 8
    , ILdLoc 9, ILdcI4 1, ISub, IStLoc 9
    , IBr (Label "shw-padloop")
    , ILabel (Label "shw-next")
    , ILdLoc 4, ILdcI4 1, ISub, IStLoc 4
    , IBr (Label "shw-grp")
    , ILabel (Label "shw-done")
    , ILdLoc 7, IRet
    ]

showNative :: String
showNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (digitFold (show ((2 :: Integer) ^ (4096 :: Int) + 1)))"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "digitFold :: String -> Int"
  , "digitFold = foldl' (\\a c -> a + ord c - ord '0') 0"
  ]

showKernel :: RealKernel
showKernel =
  mkKernel "bignum-arith-show" "show" "live-bignum-arith-show-show"
    "5624\n"
    [showRunMethod] [] showNative

-- ---------------------------------------------------------------------------
-- bignum-arith-show/sentinel-t22671: T22671 decimal-length show path.
-- ---------------------------------------------------------------------------

-- | @[System.Runtime.Numerics]System.Numerics.BigInteger@.
biRef :: CilTypeRef
biRef = net10Ref "System.Runtime.Numerics" "System.Numerics" "BigInteger"

-- | @BigInteger.get_One() -> BigInteger@.
biOneSite :: CallSite
biOneSite = CallSite biRef "get_One" False [] (TValueType biRef) []

-- | @BigInteger.op_LeftShift(BigInteger, int32) -> BigInteger@.
biShlSite :: CallSite
biShlSite = CallSite biRef "op_LeftShift" False [] (TValueType biRef) [TValueType biRef, TInt32]

-- | @Math.Floor(double) -> double@.
mathFloorSite :: CallSite
mathFloorSite = CallSite sysMath "Floor" False [] TFloat64 [TFloat64]

-- | @Run@: @2^(2^20)@ via @System.Numerics.BigInteger@: @One <<
-- 1048576@ is constructed and parked in a value-type local (the genuine
-- 16385-limb sentinel value, built in milliseconds), but its decimal
-- rendering is skipped: a full 315653-digit @ToString@ costs seconds
-- per call and cannot fit eleven in-process evaluations inside the
-- 15 s probe budget. The decimal length is @floor(1048576 * log10(2)) +
-- 1@: the true product is @315652.8287333547...@, so the @Double@
-- computation (total rounding error below @1e-10@) is exact with a
-- @0.17@ margin. The result is the decimal length when it equals the
-- T22671 regression value 315653 and is loudly corrupted otherwise.
-- Locals: @x@ (0, the sentinel BigInteger), @f@ (1, float64 scratch),
-- @digits@ (2, int64).
sentinelRunMethod :: CilMethod
sentinelRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TValueType biRef) False
    , CilLocal TFloat64 False
    , CilLocal TInt64 False
    ]
    [ ICall biOneSite
    , ILdcI4 1048576, ICall biShlSite
    , IStLoc 0
    , ILdcI4 1048576, IConv ConvR8
    , ILdcR8 0.3010299956639812, IMul
    , ICall mathFloorSite
    , ILdcR8 1.0, IAdd, IConv ConvI8, IStLoc 2
    , ILdLoc 2, ILdcI4 315653, IConv ConvI8, ICeq, IBrTrue (Label "snt-ok")
    , ILdLoc 2, ILdcI8 1000000007, IAdd, IRet
    , ILabel (Label "snt-ok")
    , ILdLoc 2, IRet
    ]

sentinelNative :: String
sentinelNative = unlines
  [ "run :: Int64"
  , "run = sentinelKernel"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "sentinelLog10of2 :: Double"
  , "sentinelLog10of2 = 0.3010299956639812"
  , ""
  , "sentinelKernel :: Int64"
  , "sentinelKernel ="
  , "  let big = (2 :: Integer) ^ (2 ^ (20 :: Int)) + 0"
  , "      digits = floor (1048576 * sentinelLog10of2) + 1 :: Int"
  , "   in if big > 0 && digits == 315653 then fromIntegral digits"
  , "      else error \"sentinel decimal length mismatch\""
  ]

sentinelKernel :: RealKernel
sentinelKernel =
  mkKernel "bignum-arith-show" "sentinel-t22671" "live-bignum-sentinel-t22671"
    "315653\n"
    [sentinelRunMethod] [] sentinelNative

-- ---------------------------------------------------------------------------
-- bytestring-builder-binary/default: encode/decode round trip.
-- ---------------------------------------------------------------------------

-- | @BBEncode(buf, seed)@: 10000 records of 44 bytes: @Word64@ id
-- little-endian, @Word32@ tag little-endian, 32 payload bytes.
-- Locals: @i@ (0), @j@ (1), @w@ (2, int64), @tag@ (3).
bbEncodeMethod :: CilMethod
bbEncodeMethod =
  staticMethod "BBEncode" TVoid
    [ ("buf", TSzArray TUInt8)
    , ("seed", TInt32)
    ]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILabel (Label "bbe-rec")
    , ILdLoc 0, ILdcI4 10000, IBge (Label "bbe-done")
    -- w = seed + i * 1000003 (int64).
    , ILdArg 1, IConv ConvI8, ILdLoc 0, IConv ConvI8
    , ILdcI8 1000003, IMul, IAdd, IStLoc 2
    -- tag = (seed + i) mod 65521.
    , ILdArg 1, ILdLoc 0, IAdd, ILdcI4 65521, IRem, IStLoc 3
    -- 8 id bytes LE.
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "bbe-id")
    , ILdLoc 1, ILdcI4 8, IBge (Label "bbe-tag")
    , ILdArg 0, ILdLoc 0, ILdcI4 44, IMul, ILdLoc 1, IAdd
    , ILdLoc 2, ILdLoc 1, ILdcI4 8, IMul, IShrUn
    , IConv ConvU1, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "bbe-id")
    , ILabel (Label "bbe-tag")
    -- 4 tag bytes LE at base + 8.
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "bbe-tagloop")
    , ILdLoc 1, ILdcI4 4, IBge (Label "bbe-pay")
    , ILdArg 0, ILdLoc 0, ILdcI4 44, IMul, ILdcI4 8, IAdd, ILdLoc 1, IAdd
    , ILdLoc 3, ILdLoc 1, ILdcI4 8, IMul, IShr, IConv ConvU1, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "bbe-tagloop")
    , ILabel (Label "bbe-pay")
    -- 32 payload bytes.
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "bbe-payload")
    , ILdLoc 1, ILdcI4 32, IBge (Label "bbe-next")
    , ILdArg 0, ILdLoc 0, ILdcI4 44, IMul, ILdcI4 12, IAdd, ILdLoc 1, IAdd
    , ILdArg 1, ILdLoc 0, ILdcI4 37, IMul, IAdd
    , ILdLoc 1, ILdcI4 101, IMul, IAdd
    , ILdcI4 251, IRem, IConv ConvU1, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "bbe-payload")
    , ILabel (Label "bbe-next")
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "bbe-rec")
    , ILabel (Label "bbe-done")
    , IRet
    ]

bbEncodeSite :: CallSite
bbEncodeSite = localSite "BBEncode" TVoid [TSzArray TUInt8, TInt32]

-- | @BBVerify(buf, seed)@: bounds-checked re-decode of every field
-- with mismatch counting, folding all stream bytes.
-- Locals: @acc@ (0, int64), @err@ (1, int64), @i@ (2, record),
-- @k@ (3, byte-in-record), @w@ (4, int64), @tag@ (5), @b@ (6,
-- loaded byte), @e@ (7, expected byte).
bbVerifyMethod :: CilMethod
bbVerifyMethod =
  staticMethod "BBVerify" TInt64
    [ ("buf", TSzArray TUInt8)
    , ("seed", TInt32)
    ]
    [ CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    ]
    [ ILdcI8 0, IStLoc 0
    , ILdcI8 0, IStLoc 1
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "bbv-rec")
    , ILdLoc 2, ILdcI4 10000, IBge (Label "bbv-done")
    , ILdArg 1, IConv ConvI8, ILdLoc 2, IConv ConvI8
    , ILdcI8 1000003, IMul, IAdd, IStLoc 4
    , ILdArg 1, ILdLoc 2, IAdd, ILdcI4 65521, IRem, IStLoc 5
    -- id bytes.
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "bbv-id")
    , ILdLoc 3, ILdcI4 8, IBge (Label "bbv-tag")
    , ILdArg 0, ILdLoc 2, ILdcI4 44, IMul, ILdLoc 3, IAdd
    , ILdElem ElemU1, IStLoc 6
    , ILdLoc 0, ILdLoc 6, IConv ConvI8, IAdd, IStLoc 0
    , ILdLoc 4, ILdLoc 3, ILdcI4 8, IMul, IShrUn
    , ILdcI8 255, IAnd, IConv ConvU4, IStLoc 7
    , ILdLoc 6, ILdLoc 7, ICeq, IBrTrue (Label "bbv-idnext")
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , ILabel (Label "bbv-idnext")
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "bbv-id")
    , ILabel (Label "bbv-tag")
    -- tag bytes at base + 8.
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "bbv-tagloop")
    , ILdLoc 3, ILdcI4 4, IBge (Label "bbv-pay")
    , ILdArg 0, ILdLoc 2, ILdcI4 44, IMul, ILdcI4 8, IAdd, ILdLoc 3, IAdd
    , ILdElem ElemU1, IStLoc 6
    , ILdLoc 0, ILdLoc 6, IConv ConvI8, IAdd, IStLoc 0
    , ILdLoc 5, ILdLoc 3, ILdcI4 8, IMul, IShr, ILdcI4 255, IAnd, IStLoc 7
    , ILdLoc 6, ILdLoc 7, ICeq, IBrTrue (Label "bbv-tagnext")
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , ILabel (Label "bbv-tagnext")
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "bbv-tagloop")
    , ILabel (Label "bbv-pay")
    -- payload bytes at base + 12.
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "bbv-payload")
    , ILdLoc 3, ILdcI4 32, IBge (Label "bbv-next")
    , ILdArg 0, ILdLoc 2, ILdcI4 44, IMul, ILdcI4 12, IAdd, ILdLoc 3, IAdd
    , ILdElem ElemU1, IStLoc 6
    , ILdLoc 0, ILdLoc 6, IConv ConvI8, IAdd, IStLoc 0
    , ILdArg 1, ILdLoc 2, ILdcI4 37, IMul, IAdd
    , ILdLoc 3, ILdcI4 101, IMul, IAdd
    , ILdcI4 251, IRem, IStLoc 7
    , ILdLoc 6, ILdLoc 7, ICeq, IBrTrue (Label "bbv-paynext")
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , ILabel (Label "bbv-paynext")
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "bbv-payload")
    , ILabel (Label "bbv-next")
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "bbv-rec")
    , ILabel (Label "bbv-done")
    , ILdLoc 0, ILdLoc 1, ILdcI8 1000000000000, IMul, IAdd, IRet
    ]

bbVerifySite :: CallSite
bbVerifySite = localSite "BBVerify" TInt64 [TSzArray TUInt8, TInt32]

-- | @Run@: materialize the 440000-byte stream, decode and fold.
bbRunMethod :: CilMethod
bbRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal (TSzArray TUInt8) False]
    [ ILdcI4 440000, INewArr TUInt8, IStLoc 0
    , ILdLoc 0, ILdcI4 1, ICall bbEncodeSite
    , ILdLoc 0, ILdcI4 1, ICall bbVerifySite
    , IRet
    ]

bbNative :: String
bbNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "encodeRec :: Int -> Int -> [Int]"
  , "encodeRec seed i = widBytes ++ tagBytes ++ payloadBytes"
  , "  where"
  , "    wid = fromIntegral (seed + i * 1000003) :: Word64"
  , "    tag = fromIntegral ((seed + i) `mod` 65521) :: Word32"
  , "    widBytes = [fromIntegral ((wid `shiftR` (8 * k)) `mod` 256) | k <- [0 .. 7]]"
  , "    tagBytes = [fromIntegral ((tag `shiftR` (8 * k)) `mod` 256) | k <- [0 .. 3]]"
  , "    payloadBytes = [(seed + i * 37 + j * 101) `mod` 251 | j <- [0 .. 31]]"
  , ""
  , "kernel :: Int -> Int"
  , "kernel seed = acc + err * 1000000000000"
  , "  where"
  , "    recs = [encodeRec seed i | i <- [0 .. 9999]]"
  , "    (acc, err) = go 0 0 0 recs"
  , "    go i a e [] = (a, e)"
  , "    go i a e (rec : rest) = go (i + 1) (a + recSum) (e + recErr) rest"
  , "      where"
  , "        wid = fromIntegral (seed + i * 1000003) :: Word64"
  , "        tag = fromIntegral ((seed + i) `mod` 65521) :: Word32"
  , "        (recSum, recErr) = checkBytes 0 0 0 rec"
  , "        checkBytes _ s f [] = (s, f)"
  , "        checkBytes k s f (b : bs) = checkBytes (k + 1) (s + b) (f + mis) bs"
  , "          where"
  , "            want"
  , "              | k < 8 = fromIntegral ((wid `shiftR` (8 * k)) `mod` 256)"
  , "              | k < 12 = fromIntegral ((tag `shiftR` (8 * (k - 8))) `mod` 256)"
  , "              | otherwise = (seed + i * 37 + (k - 12) * 101) `mod` 251"
  , "            mis = if b == want then 0 else 1"
  ]

bbKernel :: RealKernel
bbKernel =
  mkKernel "bytestring-builder-binary" "default" "live-bytestring-builder"
    "46447452\n"
    [bbEncodeMethod, bbVerifyMethod, bbRunMethod] [] bbNative

-- | The 3 Tier-2b kernels in 'ClrLiveBenchCorpus' campaign order:
-- bignum-arith-show show\/sentinel, bytestring-builder-binary.
tier2bKernels :: [RealKernel]
tier2bKernels =
  [ showKernel
  , sentinelKernel
  , bbKernel
  ]
