-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Second expanded-corpus slice (@LLVM Phase B@, cells 13-24).
--
-- Each 'BenchCell' pairs a complete @module Main (main) where@ oracle
-- program with a zero-cast 'LlvmBitcodeAst.LlvmModule' built from
-- 'LlvmPhaseBExpandedEmitter'. Oracles use wrapping 'Word64' arithmetic
-- (signed decimal via 'Int' wherever a bit pattern may exceed
-- @2^63-1@) so stdout is byte-identical to the signed LLVM printers.
module LlvmPhaseBExpandedCorpus2 (benchCells2) where

import LlvmBitcodeAst
  ( CallConv (CCC, CCFast)
  , ICmpPred (..)
  , LlvmFunc
  , LlvmInst (IExtractValue)
  , LlvmType (TyFun, TyStruct)
  , LlvmValue
  )
import LlvmPhaseBExpandedCorpus
  ( BenchCell (..)
  , mustRes
  , timedOracleFooter
  )
import LlvmPhaseBExpandedEmitter
  ( B
  , GotEntry (..)
  , add64
  , allocaArray
  , and64
  , arg
  , brTo
  , buildFunc
  , c1
  , c32
  , c64
  , callGlobal
  , callGot
  , callMustTail
  , condBrTo
  , defSpec
  , emitT
  , ffiAddDecl
  , ffiMulAddDecl
  , gepArray
  , glb
  , i1
  , i32
  , i64
  , icmp32
  , icmp64
  , load64
  , loadAtomic64
  , memcmpDecl
  , memcpyDecl
  , mkGhcModule
  , mkTimedMain
  , mul64
  , opaqueI64
  , opaqueI64Decl
  , printI64Ln
  , printNewline
  , ptr
  , putcharCall
  , retV
  , saddOvDecl
  , sdiv64
  , seedSlotName
  , select64
  , shl64
  , srem64
  , startBlock
  , store64
  , sub64
  , truncTo32
  , uaddOvDecl
  , unreachable
  , urem32
  , urem64
  , val
  , voidTy
  , xor64
  , lshr64
  , zextTo64
  )

-- ---------------------------------------------------------------------------
-- * Shared loop bodies
-- ---------------------------------------------------------------------------

-- | Carry/overflow loop: @i@ runs 1..10000000, accumulating wrapped sums
-- and carry-out counts. Pair 1 uses @sadd@ for the value and @uadd@ for
-- the flag; pair 2 uses @uadd@ for both.
carryLoopBody :: String -> Int -> B ()
carryLoopBody self retIdx = do
  -- Four args @(@i@, @acc@, @cnt@, @z@)@: @z@ is the linked-opaque zero
  -- mask. Both accumulators are xor-mixed with @z@ every iteration, so the
  -- carry recurrence is non-affine and @opt -O2@ SCEV cannot close-form the
  -- 10M-iteration loop (runtime @z == 0@ keeps values bit-identical).
  done <- icmp64 ICmpUgt (arg 0) (c64 10000000)
  condBrTo done "done" "step"
  startBlock "done"
  retV i64 (arg retIdx)
  startBlock "step"
  ovS <- callGlobal "llvm.sadd.with.overflow.i64" CCC
    (TyFun (TyStruct False [i64, i1]) [i64, i64] False)
    [c64 (-3), arg 0]
  case ovS of
    Just os -> do
      s1 <- emitT (IExtractValue (val os) [0])
      ovU1 <- callGlobal "llvm.uadd.with.overflow.i64" CCC
        (TyFun (TyStruct False [i64, i1]) [i64, i64] False)
        [c64 (-3), arg 0]
      case ovU1 of
        Just ou1 -> do
          f1e <- emitT (IExtractValue (val ou1) [1])
          ovU2 <- callGlobal "llvm.uadd.with.overflow.i64" CCC
            (TyFun (TyStruct False [i64, i1]) [i64, i64] False)
            [c64 (-7), arg 0]
          case ovU2 of
            Just ou2 -> do
              s2 <- emitT (IExtractValue (val ou2) [0])
              f2e <- emitT (IExtractValue (val ou2) [1])
              f1 <- zextTo64 (val f1e)
              f2 <- zextTo64 (val f2e)
              acc1 <- add64 (arg 1) (val s1)
              acc2 <- add64 acc1 (val s2)
              acc2x <- xor64 acc2 (arg 3)
              cnt1 <- add64 (arg 2) f1
              cnt2 <- add64 cnt1 f2
              cnt2x <- xor64 cnt2 (arg 3)
              iCarry <- add64 (arg 0) (c64 1)
              mr <- callMustTail self CCFast
                (TyFun i64 [i64, i64, i64, i64] False) [iCarry, acc2x, cnt2x, arg 3]
              case mr of
                Just r -> retV i64 (val r)
                Nothing -> unreachable
            Nothing -> retV i64 (c64 0)
        Nothing -> retV i64 (c64 0)
    Nothing -> retV i64 (c64 0)

-- | Verified divmod loop: @a = i*7+3@, @b = i+1@, @q = a/b@, @r = a%b@,
-- checking @q*b+r == a@.
divLoopBody :: String -> Int -> B ()
divLoopBody self retIdx = do
  done <- icmp64 ICmpUgt (arg 0) (c64 5000000)
  condBrTo done "done" "step"
  startBlock "done"
  retV i64 (arg retIdx)
  startBlock "step"
  a <- mul64 (arg 0) (c64 7)
  a2 <- add64 a (c64 3)
  b <- add64 (arg 0) (c64 1)
  q <- sdiv64 a2 b
  r <- srem64 a2 b
  qb <- mul64 q b
  v <- add64 qb r
  good <- icmp64 ICmpEq v a2
  g64 <- zextTo64 good
  acc1 <- add64 (arg 1) q
  acc2 <- add64 acc1 r
  ok1 <- add64 (arg 2) g64
  iDiv <- add64 (arg 0) (c64 1)
  mr <- callMustTail self CCFast
    (TyFun i64 [i64, i64, i64] False) [iDiv, acc2, ok1]
  case mr of
    Just rr -> retV i64 (val rr)
    Nothing -> unreachable

-- | Full-buffer checksum loop over @[4096 x i64]@.
sumBody :: String -> B ()
sumBody self = do
  done <- icmp64 ICmpUge (arg 0) (c64 4096)
  condBrTo done "done" "step"
  startBlock "done"
  retV i64 (arg 1)
  startBlock "step"
  p <- gepArray 4096 (arg 2) (arg 0)
  v <- load64 p
  acc1 <- add64 (arg 1) v
  iSum <- add64 (arg 0) (c64 1)
  mr <- callMustTail self CCFast
    (TyFun i64 [i64, i64, ptr] False) [iSum, acc1, arg 2]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Two-phase fill/copy loop: @i < 4096@ fills both buffers with
-- @i*2654435761@, @4096 <= i < 8192@ copies @src@ to @dst@.
fillBody :: String -> B ()
fillBody self = do
  done <- icmp64 ICmpEq (arg 0) (c64 8192)
  condBrTo done "done" "phase"
  startBlock "done"
  retV i64 (c64 0)
  startBlock "phase"
  infill <- icmp64 ICmpUlt (arg 0) (c64 4096)
  condBrTo infill "fill" "copy"
  startBlock "fill"
  w <- mul64 (arg 0) (c64 2654435761)
  pa <- gepArray 4096 (arg 1) (arg 0)
  store64 w pa
  pb <- gepArray 4096 (arg 2) (arg 0)
  store64 w pb
  iFill <- add64 (arg 0) (c64 1)
  mr <- callMustTail self CCFast
    (TyFun i64 [i64, ptr, ptr] False) [iFill, arg 1, arg 2]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable
  startBlock "copy"
  j <- sub64 (arg 0) (c64 4096)
  ps <- gepArray 4096 (arg 2) j
  v <- load64 ps
  pd <- gepArray 4096 (arg 1) j
  store64 v pd
  i2 <- add64 (arg 0) (c64 1)
  mr2 <- callMustTail self CCFast
    (TyFun i64 [i64, ptr, ptr] False) [i2, arg 1, arg 2]
  case mr2 of
    Just r2 -> retV i64 (val r2)
    Nothing -> unreachable

-- | Fill-only loop (both buffers get @i*2654435761@).
fillOnlyBody :: String -> B ()
fillOnlyBody self = do
  done <- icmp64 ICmpEq (arg 0) (c64 4096)
  condBrTo done "done" "fill"
  startBlock "done"
  retV i64 (c64 0)
  startBlock "fill"
  w <- mul64 (arg 0) (c64 2654435761)
  pa <- gepArray 4096 (arg 1) (arg 0)
  store64 w pa
  pb <- gepArray 4096 (arg 2) (arg 0)
  store64 w pb
  iCopy <- add64 (arg 0) (c64 1)
  mr <- callMustTail self CCFast
    (TyFun i64 [i64, ptr, ptr] False) [iCopy, arg 1, arg 2]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Exact 64x64 -> 128-bit multiply from 32-bit halves (i64-only).
mul128 :: LlvmValue -> LlvmValue -> B (LlvmValue, LlvmValue)
mul128 a b = do
  alo <- and64 a (c64 4294967295)
  ahi <- lshr64 a (c64 32)
  blo <- and64 b (c64 4294967295)
  bhi <- lshr64 b (c64 32)
  p0 <- mul64 alo blo
  p1 <- mul64 ahi blo
  p2 <- mul64 alo bhi
  p3 <- mul64 ahi bhi
  mid <- add64 p1 p2
  c1e <- icmp64 ICmpUlt mid p1
  c1v <- zextTo64 c1e
  sh <- shl64 mid (c64 32)
  m0 <- add64 p0 sh
  c2e <- icmp64 ICmpUlt m0 p0
  c2v <- zextTo64 c2e
  shr <- lshr64 mid (c64 32)
  c1sh <- shl64 c1v (c64 32)
  t1 <- add64 p3 shr
  t2 <- add64 t1 c1sh
  m1 <- add64 t2 c2v
  return (m1, m0)

-- | Oracle body for two value-returning entries:
-- direct\/direct\/GOT\/GOT prints (canonical output, both modes). The
-- counter start and accumulator seeds read the atomic seed slot, which
-- holds @0@ at oracle time (both modes run the oracle before any
-- chaining store), so printed values are unchanged while the loop
-- bounds are opaque to @opt -O2@ and execute for real.
mainTwoOracle :: String -> String -> B ()
mainTwoOracle e1 e2 = do
  sd <- loadAtomic64 (glb seedSlotName)
  md <- urem64 sd (c64 1024)
  i0 <- add64 (c64 1) md
  m1 <- callGlobal e1 CCFast
    (TyFun i64 [i64, i64, i64] False) [i0, sd, sd]
  case m1 of
    Just r1 -> printI64Ln (val r1)
    Nothing -> printI64Ln (c64 0)
  m2 <- callGlobal e2 CCFast
    (TyFun i64 [i64, i64, i64] False) [i0, sd, sd]
  case m2 of
    Just r2 -> printI64Ln (val r2)
    Nothing -> printI64Ln (c64 0)
  g1 <- callGot 2 (c32 0) CCFast
    (TyFun i64 [i64, i64, i64] False) [i0, sd, sd]
  case g1 of
    Just s1 -> printI64Ln (val s1)
    Nothing -> printI64Ln (c64 0)
  g2 <- callGot 2 (c32 1) CCFast
    (TyFun i64 [i64, i64, i64] False) [i0, sd, sd]
  case g2 of
    Just s2 -> printI64Ln (val s2)
    Nothing -> printI64Ln (c64 0)
  return ()

-- | Timed main for two value-returning entries.
mainTwoTimed :: String -> String -> (LlvmValue -> B LlvmValue) -> LlvmFunc
mainTwoTimed e1 e2 timed = mkTimedMain (mainTwoOracle e1 e2) timed 1

-- | Oracle body for printing entries: direct call then GOT-indirect
-- call (canonical output, both modes).
mainPrintOracle :: String -> Integer -> B ()
mainPrintOracle e slot = do
  _ <- callGlobal e CCFast (TyFun i64 [] False) []
  _ <- callGot 2 (c32 slot) CCFast (TyFun i64 [] False) []
  return ()

-- | Timed main for printing entries over a print-free compute action.
mainPrintTimed :: String -> Integer -> (LlvmValue -> B LlvmValue)
               -> Integer -> LlvmFunc
mainPrintTimed e slot timed inner =
  mkTimedMain (mainPrintOracle e slot) timed inner

-- ---------------------------------------------------------------------------
-- * Cells 13-14: carry-overflow, integer-divmod
-- ---------------------------------------------------------------------------

carryAcc13 :: LlvmFunc
carryAcc13 =
  buildFunc
    (defSpec "carryloop_acc" i64 [(i64, []), (i64, []), (i64, []), (i64, [])])
    (carryLoopBody "carryloop_acc" 1)

carryCnt13 :: LlvmFunc
carryCnt13 =
  buildFunc
    (defSpec "carryloop_cnt" i64 [(i64, []), (i64, []), (i64, []), (i64, [])])
    (carryLoopBody "carryloop_cnt" 2)

-- | Timed unit for the carry\/divmod pair loops: the counter starts
-- below the canonical bound by @sj mod 1024@, so the trip count is
-- opaque and the loop executes instead of folding to @seed + C@.
pairTimed :: String -> LlvmValue -> B LlvmValue
pairTimed e s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  md <- urem64 sO (c64 1024)
  i0 <- add64 (c64 1) md
  i0O <- add64 i0 z
  mustRes <$>
    callGlobal e CCFast (TyFun i64 [i64, i64, i64] False) [i0O, sO, sO]

-- | Oracle body for the carry pair: like 'mainTwoOracle' but threads the
-- linked-opaque zero mask @z@ as the fourth kernel argument (runtime
-- @z == 0@, so the printed values are unchanged while the loop
-- accumulators stay non-affine under @opt -O2@).
mainTwoOracleZ :: String -> String -> B ()
mainTwoOracleZ e1 e2 = do
  sd <- loadAtomic64 (glb seedSlotName)
  md <- urem64 sd (c64 1024)
  i0 <- add64 (c64 1) md
  z <- opaqueI64 (c64 0)
  m1 <- callGlobal e1 CCFast
    (TyFun i64 [i64, i64, i64, i64] False) [i0, sd, sd, z]
  case m1 of
    Just r1 -> printI64Ln (val r1)
    Nothing -> printI64Ln (c64 0)
  m2 <- callGlobal e2 CCFast
    (TyFun i64 [i64, i64, i64, i64] False) [i0, sd, sd, z]
  case m2 of
    Just r2 -> printI64Ln (val r2)
    Nothing -> printI64Ln (c64 0)
  g1 <- callGot 2 (c32 0) CCFast
    (TyFun i64 [i64, i64, i64, i64] False) [i0, sd, sd, z]
  case g1 of
    Just s1 -> printI64Ln (val s1)
    Nothing -> printI64Ln (c64 0)
  g2 <- callGot 2 (c32 1) CCFast
    (TyFun i64 [i64, i64, i64, i64] False) [i0, sd, sd, z]
  case g2 of
    Just s2 -> printI64Ln (val s2)
    Nothing -> printI64Ln (c64 0)
  return ()

-- | Timed main for the carry pair over the xor-masked kernels.
mainTwoTimedZ :: String -> String -> (LlvmValue -> B LlvmValue) -> LlvmFunc
mainTwoTimedZ e1 e2 timed = mkTimedMain (mainTwoOracleZ e1 e2) timed 1

-- | Timed unit for the carry pair: like 'pairTimed' but threads the
-- linked-opaque zero mask @z@ as the fourth kernel argument.
pairTimedZ :: String -> LlvmValue -> B LlvmValue
pairTimedZ e s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  md <- urem64 sO (c64 1024)
  i0 <- add64 (c64 1) md
  i0O <- add64 i0 z
  mustRes <$>
    callGlobal e CCFast (TyFun i64 [i64, i64, i64, i64] False) [i0O, sO, sO, z]

cell13 :: BenchCell
cell13 = BenchCell
  { bcBench = "carry-overflow"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "{-# LANGUAGE BangPatterns #-}"
      , "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "-- Strict accumulators: plain lazy lets build one thunk per"
      , "-- iteration (~110 ns/iter); bangs keep the loop register-resident"
      , "-- (~1 ns/iter) with identical values."
      , "loop13 :: Word64 -> Word64 -> Word64 -> Word64 -> (Word64, Word64)"
      , "loop13 !i !acc !cnt !n"
      , "  | i > n = (acc, cnt)"
      , "  | otherwise ="
      , "      let !s1 = 18446744073709551613 + i"
      , "          !o1 = if s1 < 18446744073709551613 then 1 else 0"
      , "          !s2 = 18446744073709551609 + i"
      , "          !o2 = if s2 < 18446744073709551609 then 1 else 0"
      , "      in loop13 (i + 1) (acc + s1 + s2) (cnt + o1 + o2) n"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let (acc, cnt) = loop13 1 0 0 10000000"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral cnt :: Int)"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral cnt :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  let s = fromIntegral salt"
      , "      (acc, cnt) = loop13 (1 + s) s s (10000000 - (s `mod` 1024))"
      , "  in return $! (fromIntegral acc + fromIntegral cnt)"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "carry-overflow/default"
      [ GotEntry "carryloop_acc" carryAcc13 (13, 0, 130, 1300)
      , GotEntry "carryloop_cnt" carryCnt13 (13, 1, 131, 1301)
      ]
      [mainTwoTimedZ "carryloop_acc" "carryloop_cnt"
        (pairTimedZ "carryloop_acc")]
      []
      [saddOvDecl, uaddOvDecl, opaqueI64Decl]
  }

divAcc14 :: LlvmFunc
divAcc14 =
  buildFunc
    (defSpec "divloop_acc" i64 [(i64, []), (i64, []), (i64, [])])
    (divLoopBody "divloop_acc" 1)

divOk14 :: LlvmFunc
divOk14 =
  buildFunc
    (defSpec "divloop_ok" i64 [(i64, []), (i64, []), (i64, [])])
    (divLoopBody "divloop_ok" 2)

cell14 :: BenchCell
cell14 = BenchCell
  { bcBench = "integer-divmod"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "{-# LANGUAGE BangPatterns #-}"
      , "module Main (main) where"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "-- Strict accumulators (see loop13): identical values at ~1 ns/iter"
      , "-- instead of thunk-building ~290 ns/iter."
      , "loop14 :: Int -> Int -> Int -> Int -> (Int, Int)"
      , "loop14 !i !acc !ok !n"
      , "  | i > n = (acc, ok)"
      , "  | otherwise ="
      , "      let !a = i * 7 + 3"
      , "          !b = i + 1"
      , "          !q = a `div` b"
      , "          !r = a `mod` b"
      , "          !ok1 = if q * b + r == a then ok + 1 else ok"
      , "      in loop14 (i + 1) (acc + q + r) ok1 n"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let (acc, ok) = loop14 1 0 0 5000000"
      , "  print acc"
      , "  print ok"
      , "  print acc"
      , "  print ok"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  let (acc, ok) = loop14 (1 + salt) salt salt (5000000 - (salt `mod` 1024))"
      , "  in return $! (acc + ok)"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "integer-divmod/default"
      [ GotEntry "divloop_acc" divAcc14 (14, 0, 140, 1400)
      , GotEntry "divloop_ok" divOk14 (14, 1, 141, 1401)
      ]
      [mainTwoTimed "divloop_acc" "divloop_ok"
        (pairTimed "divloop_acc")]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * Cells 15-17: bytearray-compare-copy (eq, first-diff, last-diff)
-- ---------------------------------------------------------------------------

fill15 :: LlvmFunc
fill15 =
  buildFunc
    (defSpec "baceq_fillcopy" i64 [(i64, []), (ptr, []), (ptr, [])])
    (fillBody "baceq_fillcopy")

sum15 :: LlvmFunc
sum15 =
  buildFunc
    (defSpec "baceq_sum" i64 [(i64, []), (i64, []), (ptr, [])])
    (sumBody "baceq_sum")

kernel15 :: LlvmFunc
kernel15 = buildFunc (defSpec "baceq" i64 []) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "baceq_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  brTo "cmp1"
  startBlock "cmp1"
  mm1 <- callGlobal "memcmp" CCC
    (TyFun i32 [ptr, ptr, i64] False) [a, b, c64 32768]
  case mm1 of
    Just m1 -> do
      nz1 <- icmp32 ICmpNe (val m1) (c32 0)
      e1 <- select64 nz1 (c64 0) (c64 1)
      pc <- gepArray 4096 a (c64 7)
      store64 (c64 12345) pc
      mm2 <- callGlobal "memcmp" CCC
        (TyFun i32 [ptr, ptr, i64] False) [a, b, c64 32768]
      case mm2 of
        Just m2 -> do
          nz2 <- icmp32 ICmpNe (val m2) (c32 0)
          e2 <- select64 nz2 (c64 0) (c64 1)
          ms <- callGlobal "baceq_sum" CCFast
            (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
          case ms of
            Just s -> do
              printI64Ln e1
              printI64Ln e2
              printI64Ln (val s)
              retV i64 (c64 0)
            Nothing -> retV i64 (c64 0)
        Nothing -> retV i64 (c64 0)
    Nothing -> retV i64 (c64 0)

-- | Print-free timed compute for cell 15: fill, two compares with the
-- mid-loop corruption, checksum. Memory traffic defeats folding.
timed15 :: LlvmFunc
timed15 = buildFunc (defSpec "baceq_timed" i64 [(i64, [])]) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "baceq_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  mm1 <- callGlobal "memcmp" CCC
    (TyFun i32 [ptr, ptr, i64] False) [a, b, c64 32768]
  case mm1 of
    Just m1 -> do
      nz1 <- icmp32 ICmpNe (val m1) (c32 0)
      e1 <- select64 nz1 (c64 0) (c64 1)
      pc <- gepArray 4096 a (c64 7)
      store64 (c64 12345) pc
      mm2 <- callGlobal "memcmp" CCC
        (TyFun i32 [ptr, ptr, i64] False) [a, b, c64 32768]
      case mm2 of
        Just m2 -> do
          nz2 <- icmp32 ICmpNe (val m2) (c32 0)
          e2 <- select64 nz2 (c64 0) (c64 1)
          ms <- callGlobal "baceq_sum" CCFast
            (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
          case ms of
            Just s -> do
              t <- add64 e1 e2
              r <- add64 t (val s)
              retV i64 r
            Nothing -> unreachable
        Nothing -> unreachable
    Nothing -> unreachable

cell15 :: BenchCell
cell15 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "eq"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "pat15 :: Word64 -> Word64"
      , "pat15 i = i * 2654435761"
      , "buf15 :: [Word64]"
      , "buf15 = map pat15 [0 .. 4095]"
      , "corrupt15 :: [Word64]"
      , "corrupt15 = take 7 buf15 ++ [12345] ++ drop 8 buf15"
      , "chk15 :: Word64"
      , "chk15 = sum corrupt15"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print (1 :: Int)"
      , "  print (0 :: Int)"
      , "  print (fromIntegral chk15 :: Int)"
      , "  print (1 :: Int)"
      , "  print (0 :: Int)"
      , "  print (fromIntegral chk15 :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  return $! sum [shot (salt + j) | j <- [1 .. 12 :: Int]]"
      , "  where"
      , "    buf = map pat15 [0 .. 4095]"
      , "    chk s = sum (take 7 buf ++ [12345 + s] ++ drop 8 buf)"
      , "    shot s = fromIntegral (chk (fromIntegral s))"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bytearray-compare-copy/eq"
      [ GotEntry "baceq_fillcopy" fill15 (15, 0, 150, 1500)
      , GotEntry "baceq" kernel15 (15, 1, 151, 1501)
      ]
      [ mainPrintTimed "baceq" 1
          (\s -> mustRes <$>
            callGlobal "baceq_timed" CCFast (TyFun i64 [i64] False) [s])
          12
      , sum15
      , timed15
      ]
      []
      [memcmpDecl]
  }

fill16 :: LlvmFunc
fill16 =
  buildFunc
    (defSpec "bafirst_fillcopy" i64 [(i64, []), (ptr, []), (ptr, [])])
    (fillBody "bafirst_fillcopy")

sum16 :: LlvmFunc
sum16 =
  buildFunc
    (defSpec "bafirst_sum" i64 [(i64, []), (i64, []), (ptr, [])])
    (sumBody "bafirst_sum")

find16 :: LlvmFunc
find16 = buildFunc
  (defSpec "bafirst_find" i64 [(i64, []), (ptr, []), (ptr, [])]) $ do
    end <- icmp64 ICmpEq (arg 0) (c64 4096)
    condBrTo end "cap" "load"
    startBlock "cap"
    retV i64 (c64 4096)
    startBlock "load"
    pa <- gepArray 4096 (arg 1) (arg 0)
    va <- load64 pa
    pb <- gepArray 4096 (arg 2) (arg 0)
    vb <- load64 pb
    d <- icmp64 ICmpNe va vb
    condBrTo d "hit" "next"
    startBlock "hit"
    retV i64 (arg 0)
    startBlock "next"
    iFirst <- add64 (arg 0) (c64 1)
    mr <- callMustTail "bafirst_find" CCFast
      (TyFun i64 [i64, ptr, ptr] False) [iFirst, arg 1, arg 2]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

kernel16 :: LlvmFunc
kernel16 = buildFunc (defSpec "bafirst" i64 []) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "bafirst_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  brTo "work"
  startBlock "work"
  pc <- gepArray 4096 a (c64 1234)
  store64 (c64 999) pc
  mf <- callGlobal "bafirst_find" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  case mf of
    Just f -> do
      ms <- callGlobal "bafirst_sum" CCFast
        (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
      case ms of
        Just s -> do
          printI64Ln (val f)
          printI64Ln (val s)
          retV i64 (c64 0)
        Nothing -> retV i64 (c64 0)
    Nothing -> retV i64 (c64 0)

-- | Print-free timed compute for cell 16: fill, first-diff search,
-- checksum.
timed16 :: LlvmFunc
timed16 = buildFunc (defSpec "bafirst_timed" i64 [(i64, [])]) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "bafirst_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  pc <- gepArray 4096 a (c64 1234)
  store64 (c64 999) pc
  mf <- callGlobal "bafirst_find" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  case mf of
    Just f -> do
      ms <- callGlobal "bafirst_sum" CCFast
        (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
      case ms of
        Just s -> do
          r <- add64 (val f) (val s)
          retV i64 r
        Nothing -> unreachable
    Nothing -> unreachable

cell16 :: BenchCell
cell16 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "first-diff"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "safeHead16 :: [a] -> a"
      , "safeHead16 (y : _) = y"
      , "safeHead16 [] = error \"bytearray-compare-copy: empty diff\""
      , "pat16 :: Word64 -> Word64"
      , "pat16 i = i * 2654435761"
      , "buf16 :: [Word64]"
      , "buf16 = map pat16 [0 .. 4095]"
      , "corrupt16 :: [Word64]"
      , "corrupt16 = take 1234 buf16 ++ [999] ++ drop 1235 buf16"
      , "first16 :: Word64"
      , "first16 = safeHead16 [i | (i, x, y) <- zip3 [0 ..] buf16 corrupt16, x /= y]"
      , "chk16 :: Word64"
      , "chk16 = sum corrupt16"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print first16"
      , "  print (fromIntegral chk16 :: Int)"
      , "  print first16"
      , "  print (fromIntegral chk16 :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  return $! sum [shot (salt + j) | j <- [1 .. 12 :: Int]]"
      , "  where"
      , "    buf = map pat16 [0 .. 4095]"
      , "    cor s = take 1234 buf ++ [999 + fromIntegral s] ++ drop 1235 buf"
      , "    f s = safeHead16 [i | (i, x, y) <- zip3 [0 ..] buf (cor s), x /= y]"
      , "    c s = sum (cor s)"
      , "    shot s = fromIntegral (f s) + fromIntegral (c s)"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bytearray-compare-copy/first-diff"
      [ GotEntry "bafirst_fillcopy" fill16 (16, 0, 160, 1600)
      , GotEntry "bafirst" kernel16 (16, 1, 161, 1601)
      ]
      [ mainPrintTimed "bafirst" 1
          (\s -> mustRes <$>
            callGlobal "bafirst_timed" CCFast (TyFun i64 [i64] False) [s])
          12
      , find16
      , sum16
      , timed16
      ]
      []
      []
  }

fill17 :: LlvmFunc
fill17 =
  buildFunc
    (defSpec "blast_fillcopy" i64 [(i64, []), (ptr, []), (ptr, [])])
    (fillBody "blast_fillcopy")

sum17 :: LlvmFunc
sum17 =
  buildFunc
    (defSpec "blast_sum" i64 [(i64, []), (i64, []), (ptr, [])])
    (sumBody "blast_sum")

find17 :: LlvmFunc
find17 = buildFunc
  (defSpec "blast_find" i64 [(i64, []), (ptr, []), (ptr, [])]) $ do
    neg <- icmp64 ICmpSlt (arg 0) (c64 0)
    condBrTo neg "none" "load"
    startBlock "none"
    retV i64 (c64 (-1))
    startBlock "load"
    pa <- gepArray 4096 (arg 1) (arg 0)
    va <- load64 pa
    pb <- gepArray 4096 (arg 2) (arg 0)
    vb <- load64 pb
    d <- icmp64 ICmpNe va vb
    condBrTo d "hit" "next"
    startBlock "hit"
    retV i64 (arg 0)
    startBlock "next"
    iLast <- sub64 (arg 0) (c64 1)
    mr <- callMustTail "blast_find" CCFast
      (TyFun i64 [i64, ptr, ptr] False) [iLast, arg 1, arg 2]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

kernel17 :: LlvmFunc
kernel17 = buildFunc (defSpec "blast" i64 []) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "blast_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  brTo "work"
  startBlock "work"
  pc <- gepArray 4096 a (c64 3000)
  store64 (c64 777) pc
  mf <- callGlobal "blast_find" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 4095, a, b]
  case mf of
    Just f -> do
      ms <- callGlobal "blast_sum" CCFast
        (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
      case ms of
        Just s -> do
          printI64Ln (val f)
          printI64Ln (val s)
          retV i64 (c64 0)
        Nothing -> retV i64 (c64 0)
    Nothing -> retV i64 (c64 0)

-- | Print-free timed compute for cell 17: fill, last-diff search,
-- checksum.
timed17 :: LlvmFunc
timed17 = buildFunc (defSpec "blast_timed" i64 [(i64, [])]) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "blast_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  pc <- gepArray 4096 a (c64 3000)
  store64 (c64 777) pc
  mf <- callGlobal "blast_find" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 4095, a, b]
  case mf of
    Just f -> do
      ms <- callGlobal "blast_sum" CCFast
        (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
      case ms of
        Just s -> do
          r <- add64 (val f) (val s)
          retV i64 r
        Nothing -> unreachable
    Nothing -> unreachable

cell17 :: BenchCell
cell17 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "last-diff"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "safeLast17 :: [a] -> a"
      , "safeLast17 [y] = y"
      , "safeLast17 (_ : ys) = safeLast17 ys"
      , "safeLast17 [] = error \"bytearray-compare-copy: empty diff\""
      , "pat17 :: Word64 -> Word64"
      , "pat17 i = i * 2654435761"
      , "buf17 :: [Word64]"
      , "buf17 = map pat17 [0 .. 4095]"
      , "corrupt17 :: [Word64]"
      , "corrupt17 = take 3000 buf17 ++ [777] ++ drop 3001 buf17"
      , "last17 :: Word64"
      , "last17 = safeLast17 [i | (i, x, y) <- zip3 [0 ..] buf17 corrupt17, x /= y]"
      , "chk17 :: Word64"
      , "chk17 = sum corrupt17"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print last17"
      , "  print (fromIntegral chk17 :: Int)"
      , "  print last17"
      , "  print (fromIntegral chk17 :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = return $! (fromIntegral f + fromIntegral c)"
      , "  where"
      , "    buf = map pat17 [0 .. 4095]"
      , "    cor = take 3000 buf ++ [777 + fromIntegral salt] ++ drop 3001 buf"
      , "    f = safeLast17 [i | (i, x, y) <- zip3 [0 ..] buf cor, x /= y]"
      , "    c = sum cor"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bytearray-compare-copy/last-diff"
      [ GotEntry "blast_fillcopy" fill17 (17, 0, 170, 1700)
      , GotEntry "blast" kernel17 (17, 1, 171, 1701)
      ]
      [ mainPrintTimed "blast" 1
          (\s -> mustRes <$>
            callGlobal "blast_timed" CCFast (TyFun i64 [i64] False) [s])
          10
      , find17
      , sum17
      , timed17
      ]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * Cells 18-19: bytearray copy, addr-scan-copy
-- ---------------------------------------------------------------------------

fill18 :: LlvmFunc
fill18 =
  buildFunc
    (defSpec "bacopy_fill" i64 [(i64, []), (ptr, []), (ptr, [])])
    (fillOnlyBody "bacopy_fill")

sum18 :: LlvmFunc
sum18 =
  buildFunc
    (defSpec "bacopy_sum" i64 [(i64, []), (i64, []), (ptr, [])])
    (sumBody "bacopy_sum")

kernel18 :: LlvmFunc
kernel18 = buildFunc (defSpec "bacopy" i64 []) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "bacopy_fill" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  brTo "copy"
  startBlock "copy"
  _ <- callGlobal "llvm.memcpy.p0.p0.i64" CCC
    (TyFun voidTy [ptr, ptr, i64, i1] False)
    [a, b, c64 32768, c1 False]
  ms <- callGlobal "bacopy_sum" CCFast
    (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
  case ms of
    Just s -> do
      printI64Ln (val s)
      retV i64 (c64 0)
    Nothing -> retV i64 (c64 0)

-- | Print-free timed compute for cell 18: fill, 32 KiB copy,
-- checksum.
timed18 :: LlvmFunc
timed18 = buildFunc (defSpec "bacopy_timed" i64 [(i64, [])]) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "bacopy_fill" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  _ <- callGlobal "llvm.memcpy.p0.p0.i64" CCC
    (TyFun voidTy [ptr, ptr, i64, i1] False)
    [a, b, c64 32768, c1 False]
  ms <- callGlobal "bacopy_sum" CCFast
    (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
  case ms of
    Just s -> retV i64 (val s)
    Nothing -> unreachable

cell18 :: BenchCell
cell18 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "copy"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "pat18 :: Word64 -> Word64"
      , "pat18 i = i * 2654435761"
      , "buf18 :: [Word64]"
      , "buf18 = map pat18 [0 .. 4095]"
      , "chk18 :: Word64"
      , "chk18 = sum buf18"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print (fromIntegral chk18 :: Int)"
      , "  print (fromIntegral chk18 :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  return $! sum [shot (salt + j) | j <- [1 .. 32 :: Int]]"
      , "  where"
      , "    shot s = fromIntegral (sum (map (pat18 . (+ fromIntegral s)) [0 .. 4095]))"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bytearray-compare-copy/copy"
      [ GotEntry "bacopy_fill" fill18 (18, 0, 180, 1800)
      , GotEntry "bacopy" kernel18 (18, 1, 181, 1801)
      ]
      [ mainPrintTimed "bacopy" 1
          (\s -> mustRes <$>
            callGlobal "bacopy_timed" CCFast (TyFun i64 [i64] False) [s])
          32
      , sum18
      , timed18
      ]
      []
      [memcpyDecl]
  }

fill19 :: LlvmFunc
fill19 =
  buildFunc
    (defSpec "bascan_fillcopy" i64 [(i64, []), (ptr, []), (ptr, [])])
    (fillBody "bascan_fillcopy")

scan19 :: LlvmFunc
scan19 = buildFunc
  (defSpec "bascan_scan" i64 [(i64, []), (i64, []), (ptr, [])]) $ do
    done <- icmp64 ICmpUge (arg 0) (c64 4096)
    condBrTo done "done" "step"
    startBlock "done"
    retV i64 (arg 1)
    startBlock "step"
    p <- gepArray 4096 (arg 2) (arg 0)
    v <- load64 p
    acc1 <- add64 (arg 1) v
    iScan <- add64 (arg 0) (c64 8)
    mr <- callMustTail "bascan_scan" CCFast
      (TyFun i64 [i64, i64, ptr] False) [iScan, acc1, arg 2]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

sum19 :: LlvmFunc
sum19 =
  buildFunc
    (defSpec "bascan_sum" i64 [(i64, []), (i64, []), (ptr, [])])
    (sumBody "bascan_sum")

kernel19 :: LlvmFunc
kernel19 = buildFunc (defSpec "bascan" i64 []) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "bascan_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  brTo "work"
  startBlock "work"
  mg <- callGlobal "bascan_scan" CCFast
    (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
  case mg of
    Just g -> do
      _ <- callGlobal "llvm.memcpy.p0.p0.i64" CCC
        (TyFun voidTy [ptr, ptr, i64, i1] False)
        [a, b, c64 32768, c1 False]
      ms <- callGlobal "bascan_sum" CCFast
        (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
      case ms of
        Just s -> do
          printI64Ln (val g)
          printI64Ln (val s)
          retV i64 (c64 0)
        Nothing -> retV i64 (c64 0)
    Nothing -> retV i64 (c64 0)

-- | Print-free timed compute for cell 19: fill, strided scan, 32 KiB
-- copy, checksum.
timed19 :: LlvmFunc
timed19 = buildFunc (defSpec "bascan_timed" i64 [(i64, [])]) $ do
  a <- allocaArray 4096
  b <- allocaArray 4096
  _ <- callGlobal "bascan_fillcopy" CCFast
    (TyFun i64 [i64, ptr, ptr] False) [c64 0, a, b]
  mg <- callGlobal "bascan_scan" CCFast
    (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
  case mg of
    Just g -> do
      _ <- callGlobal "llvm.memcpy.p0.p0.i64" CCC
        (TyFun voidTy [ptr, ptr, i64, i1] False)
        [a, b, c64 32768, c1 False]
      ms <- callGlobal "bascan_sum" CCFast
        (TyFun i64 [i64, i64, ptr] False) [c64 0, c64 0, a]
      case ms of
        Just s -> do
          r <- add64 (val g) (val s)
          retV i64 r
        Nothing -> unreachable
    Nothing -> unreachable

cell19 :: BenchCell
cell19 = BenchCell
  { bcBench = "addr-scan-copy"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "pat19 :: Word64 -> Word64"
      , "pat19 i = i * 2654435761"
      , "buf19 :: [Word64]"
      , "buf19 = map pat19 [0 .. 4095]"
      , "strided19 :: Word64"
      , "strided19 = sum [w | (i, w) <- zip [0 ..] buf19, i `mod` (8 :: Integer) == 0]"
      , "chk19 :: Word64"
      , "chk19 = sum buf19"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print (fromIntegral strided19 :: Int)"
      , "  print (fromIntegral chk19 :: Int)"
      , "  print (fromIntegral strided19 :: Int)"
      , "  print (fromIntegral chk19 :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = return $! (fromIntegral s + fromIntegral c)"
      , "  where"
      , "    buf = map (pat19 . (+ fromIntegral salt)) [0 .. 4095]"
      , "    s = sum [w | (i, w) <- zip [0 ..] buf, i `mod` (8 :: Integer) == 0]"
      , "    c = sum buf"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "addr-scan-copy/default"
      [ GotEntry "bascan_fillcopy" fill19 (19, 0, 190, 1900)
      , GotEntry "bascan" kernel19 (19, 1, 191, 1901)
      ]
      [ mainPrintTimed "bascan" 1
          (\s -> mustRes <$>
            callGlobal "bascan_timed" CCFast (TyFun i64 [i64] False) [s])
          10
      , scan19
      , sum19
      , timed19
      ]
      []
      [memcpyDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cells 20-21: bignum-arith-show (arith, show)
-- ---------------------------------------------------------------------------

-- | Genuine 4-limb bignum step: @bigarith_loop i state@ loads the
-- four limbs from the @[4 x i64]@ state array, advances the wrapping
-- multiply-add recurrence, and stores the limbs back. Multi-limb array
-- traffic (not scalar SSA) so the compute cannot constant-fold once
-- the limbs are seed-derived.
loop20 :: LlvmFunc
loop20 = buildFunc
  (defSpec "bigarith_loop" i64 [(i64, []), (ptr, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 5000000)
    condBrTo done "done" "step"
    startBlock "done"
    retV i64 (c64 0)
    startBlock "step"
    p0 <- gepArray 4 (arg 1) (c64 0)
    l0 <- load64 p0
    p1 <- gepArray 4 (arg 1) (c64 1)
    l1 <- load64 p1
    p2 <- gepArray 4 (arg 1) (c64 2)
    l2 <- load64 p2
    p3 <- gepArray 4 (arg 1) (c64 3)
    l3 <- load64 p3
    n0 <- add64 l0 l1
    n1 <- add64 l1 l2
    n2 <- add64 l2 l3
    n3 <- add64 l3 n0
    m0 <- mul64 n0 (c64 3)
    m1 <- mul64 n1 (c64 5)
    m2 <- mul64 n2 (c64 7)
    m3 <- mul64 n3 (c64 11)
    store64 m0 p0
    store64 m1 p1
    store64 m2 p2
    store64 m3 p3
    iArith <- add64 (arg 0) (c64 1)
    mr <- callMustTail "bigarith_loop" CCFast
      (TyFun i64 [i64, ptr] False) [iArith, arg 1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Initialize a fresh 4-limb state array (1, 2, 3, 4) plus @s@.
initLimbs20 :: LlvmValue -> LlvmValue -> B ()
initLimbs20 st s = do
  p0 <- gepArray 4 st (c64 0)
  l0 <- add64 (c64 1) s
  store64 l0 p0
  p1 <- gepArray 4 st (c64 1)
  l1 <- add64 (c64 2) s
  store64 l1 p1
  p2 <- gepArray 4 st (c64 2)
  l2 <- add64 (c64 3) s
  store64 l2 p2
  p3 <- gepArray 4 st (c64 3)
  l3 <- add64 (c64 4) s
  store64 l3 p3

-- | Print the four limbs of a state array.
printLimbs20 :: LlvmValue -> B ()
printLimbs20 st = do
  p0 <- gepArray 4 st (c64 0)
  printI64Ln =<< load64 p0
  p1 <- gepArray 4 st (c64 1)
  printI64Ln =<< load64 p1
  p2 <- gepArray 4 st (c64 2)
  printI64Ln =<< load64 p2
  p3 <- gepArray 4 st (c64 3)
  printI64Ln =<< load64 p3

top20 :: LlvmFunc
top20 = buildFunc (defSpec "bigarith" i64 []) $ do
  st <- allocaArray 4
  initLimbs20 st (c64 0)
  _ <- callGlobal "bigarith_loop" CCFast
    (TyFun i64 [i64, ptr] False) [c64 0, st]
  printLimbs20 st
  retV i64 (c64 0)

main20Oracle :: B ()
main20Oracle = do
  st <- allocaArray 4
  initLimbs20 st (c64 0)
  _ <- callGlobal "bigarith_loop" CCFast
    (TyFun i64 [i64, ptr] False) [c64 0, st]
  printLimbs20 st
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

-- | Timed unit: fresh seeded 4-limb array, full 5M-iteration run, fold
-- limb 0 into the result. Identical trip count to the oracle run.
timed20 :: LlvmValue -> B LlvmValue
timed20 s = do
  st <- allocaArray 4
  initLimbs20 st s
  _ <- callGlobal "bigarith_loop" CCFast
    (TyFun i64 [i64, ptr] False) [c64 0, st]
  p0 <- gepArray 4 st (c64 0)
  load64 p0

cell20 :: BenchCell
cell20 = BenchCell
  { bcBench = "bignum-arith-show"
  , bcVariant = "arith"
  , bcOracle = unlines
      [ "{-# LANGUAGE BangPatterns #-}"
      , "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "-- Strict lanes (see loop13): identical values, register-resident."
      , "loop20 :: Word64 -> Word64 -> Word64 -> Word64 -> Word64"
      , "  -> (Word64, Word64, Word64, Word64)"
      , "loop20 !i !l0 !l1 !l2 !l3"
      , "  | i == 5000000 = (l0, l1, l2, l3)"
      , "  | otherwise ="
      , "      let !a0 = l0 + l1"
      , "          !a1 = l1 + l2"
      , "          !a2 = l2 + l3"
      , "          !a3 = l3 + a0"
      , "      in loop20 (i + 1) (a0 * 3) (a1 * 5) (a2 * 7) (a3 * 11)"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let (l0, l1, l2, l3) = loop20 0 1 2 3 4"
      , "      outs = map (fromIntegral :: Word64 -> Int) [l0, l1, l2, l3]"
      , "  mapM_ print outs"
      , "  mapM_ print outs"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  let s = fromIntegral salt"
      , "      (l0, l1, l2, l3) = loop20 0 (1 + s) (2 + s) (3 + s) (4 + s)"
      , "  in return $! (fromIntegral l0 + fromIntegral l1 + fromIntegral l2 + fromIntegral l3)"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bignum-arith-show/arith"
      [ GotEntry "bigarith_loop" loop20 (20, 0, 200, 2000)
      , GotEntry "bigarith" top20 (20, 1, 201, 2001)
      ]
      [mkTimedMain main20Oracle timed20 1]
      []
      []
  }

hexLimb21 :: LlvmFunc
hexLimb21 = buildFunc
  (defSpec "hexlimb" i64 [(i64, []), (i64, [])]) $ do
    neg <- icmp64 ICmpSlt (arg 1) (c64 0)
    condBrTo neg "done" "digit"
    startBlock "done"
    retV i64 (c64 0)
    startBlock "digit"
    sh <- mul64 (arg 1) (c64 4)
    sv <- lshr64 (arg 0) sh
    nib <- and64 sv (c64 15)
    lt <- icmp64 ICmpUlt nib (c64 10)
    ch0 <- add64 nib (c64 48)
    ch1 <- add64 nib (c64 87)
    ch <- select64 lt ch0 ch1
    cch <- truncTo32 ch
    putcharCall cch
    k1 <- sub64 (arg 1) (c64 1)
    mr <- callMustTail "hexlimb" CCFast
      (TyFun i64 [i64, i64] False) [arg 0, k1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Genuine 256-bit bignum step: @bigshow_loop i state@ advances the
-- two 128-bit multiply-accumulate chains over a @[6 x i64]@ state
-- array @[a0, a1, r0, r1, r2, r3]@. Multi-limb array traffic (not
-- scalar SSA) so the compute cannot constant-fold once the inputs are
-- seed-derived.
loop21 :: LlvmFunc
loop21 = buildFunc
  (defSpec "bigshow_loop" i64 [(i64, []), (ptr, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 2000000)
    condBrTo done "done" "step"
    startBlock "done"
    retV i64 (c64 0)
    startBlock "step"
    pa0 <- gepArray 6 (arg 1) (c64 0)
    a0 <- load64 pa0
    pa1 <- gepArray 6 (arg 1) (c64 1)
    a1 <- load64 pa1
    pr0 <- gepArray 6 (arg 1) (c64 2)
    r0 <- load64 pr0
    pr1 <- gepArray 6 (arg 1) (c64 3)
    r1 <- load64 pr1
    pr2 <- gepArray 6 (arg 1) (c64 4)
    r2 <- load64 pr2
    pr3 <- gepArray 6 (arg 1) (c64 5)
    r3 <- load64 pr3
    mres <- mul128 a0 (c64 1442695040888963407)
    case mres of
      (m1, m0) -> do
        nres <- mul128 a1 (c64 3242171522198986857)
        case nres of
          (n1, n0) -> do
            r0n <- add64 r0 m0
            r1n <- add64 r1 m1
            r2n <- add64 r2 n0
            r3n <- add64 r3 n1
            a0n <- add64 a0 (c64 1)
            store64 a0n pa0
            store64 r0n pr0
            store64 r1n pr1
            store64 r2n pr2
            store64 r3n pr3
            iShow <- add64 (arg 0) (c64 1)
            mr <- callMustTail "bigshow_loop" CCFast
              (TyFun i64 [i64, ptr] False) [iShow, arg 1]
            case mr of
              Just r -> retV i64 (val r)
              Nothing -> unreachable

-- | Initialize a fresh 6-limb show state (canonical RNG seeds plus
-- @s@ on every lane).
initLimbs21 :: LlvmValue -> LlvmValue -> B ()
initLimbs21 st s = do
  p0 <- gepArray 6 st (c64 0)
  a0 <- add64 (c64 6364136223846793005) s
  store64 a0 p0
  p1 <- gepArray 6 st (c64 1)
  a1 <- add64 (c64 2862933555777941757) s
  store64 a1 p1
  p2 <- gepArray 6 st (c64 2)
  store64 s p2
  p3 <- gepArray 6 st (c64 3)
  store64 s p3
  p4 <- gepArray 6 st (c64 4)
  store64 s p4
  p5 <- gepArray 6 st (c64 5)
  store64 s p5

-- | Print the accumulated 256-bit value big-endian (r3-r2-r1-r0).
printHex21 :: LlvmValue -> B ()
printHex21 st = do
  p5 <- gepArray 6 st (c64 5)
  l5 <- load64 p5
  _ <- callGlobal "hexlimb" CCFast
    (TyFun i64 [i64, i64] False) [l5, c64 15]
  putcharCall (c32 45)
  p4 <- gepArray 6 st (c64 4)
  l4 <- load64 p4
  _ <- callGlobal "hexlimb" CCFast
    (TyFun i64 [i64, i64] False) [l4, c64 15]
  putcharCall (c32 45)
  p3 <- gepArray 6 st (c64 3)
  l3 <- load64 p3
  _ <- callGlobal "hexlimb" CCFast
    (TyFun i64 [i64, i64] False) [l3, c64 15]
  putcharCall (c32 45)
  p2 <- gepArray 6 st (c64 2)
  l2 <- load64 p2
  _ <- callGlobal "hexlimb" CCFast
    (TyFun i64 [i64, i64] False) [l2, c64 15]
  printNewline

top21 :: LlvmFunc
top21 = buildFunc (defSpec "bigshow" i64 []) $ do
  st <- allocaArray 6
  initLimbs21 st (c64 0)
  _ <- callGlobal "bigshow_loop" CCFast
    (TyFun i64 [i64, ptr] False) [c64 0, st]
  printHex21 st
  retV i64 (c64 0)

main21Oracle :: B ()
main21Oracle = do
  st <- allocaArray 6
  initLimbs21 st (c64 0)
  _ <- callGlobal "bigshow_loop" CCFast
    (TyFun i64 [i64, ptr] False) [c64 0, st]
  printHex21 st
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

-- | Timed unit: fresh seeded 6-limb array, full 2M-iteration run; all
-- six lanes fold into the result via xor, so every multiply-accumulate
-- chain stays live (reading back a single limb lets @opt -O2@ delete
-- the other three chains). Identical trip count to the oracle run.
timed21 :: LlvmValue -> B LlvmValue
timed21 s = do
  st <- allocaArray 6
  initLimbs21 st s
  _ <- callGlobal "bigshow_loop" CCFast
    (TyFun i64 [i64, ptr] False) [c64 0, st]
  p0 <- gepArray 6 st (c64 0)
  l0 <- load64 p0
  p1 <- gepArray 6 st (c64 1)
  l1 <- load64 p1
  p2 <- gepArray 6 st (c64 2)
  l2 <- load64 p2
  p3 <- gepArray 6 st (c64 3)
  l3 <- load64 p3
  p4 <- gepArray 6 st (c64 4)
  l4 <- load64 p4
  p5 <- gepArray 6 st (c64 5)
  l5 <- load64 p5
  x01 <- xor64 l0 l1
  x23 <- xor64 l2 l3
  x45 <- xor64 l4 l5
  x0123 <- xor64 x01 x23
  xor64 x0123 x45

cell21 :: BenchCell
cell21 = BenchCell
  { bcBench = "bignum-arith-show"
  , bcVariant = "show"
  , bcOracle = unlines
      [ "{-# LANGUAGE BangPatterns #-}"
      , "module Main (main) where"
      , "import Data.Bits (shiftL, shiftR, (.&.))"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import Numeric (showHex)"
      , "import System.Environment (getArgs)"
      , "-- Strict lanes (see loop13): identical values, register-resident."
      , "mul21 :: Word64 -> Word64 -> (Word64, Word64)"
      , "mul21 !a !b ="
      , "  let !alo = a .&. 4294967295"
      , "      !ahi = a `shiftR` 32"
      , "      !blo = b .&. 4294967295"
      , "      !bhi = b `shiftR` 32"
      , "      !p0 = alo * blo"
      , "      !p1 = ahi * blo"
      , "      !p2 = alo * bhi"
      , "      !p3 = ahi * bhi"
      , "      !mid = p1 + p2"
      , "      !c1 = if mid < p1 then 1 else 0"
      , "      !m0 = p0 + (mid `shiftL` 32)"
      , "      !c2 = if m0 < p0 then 1 else 0"
      , "      !m1 = p3 + (mid `shiftR` 32) + (c1 `shiftL` 32) + c2"
      , "  in (m1, m0)"
      , "loop21 :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64"
      , "  -> (Word64, Word64, Word64, Word64)"
      , "loop21 !i !a0 !a1 !r0 !r1 !r2 !r3"
      , "  | i == 2000000 = (r3, r2, r1, r0)"
      , "  | otherwise ="
      , "      let !(m1, m0) = mul21 a0 1442695040888963407"
      , "          !(n1, n0) = mul21 a1 3242171522198986857"
      , "      in loop21 (i + 1) (a0 + 1) a1 (r0 + m0) (r1 + m1) (r2 + n0) (r3 + n1)"
      , "pad21 :: String -> String"
      , "pad21 s = replicate (16 - length s) '0' ++ s"
      , "hex21 :: Word64 -> Word64 -> Word64 -> Word64 -> String"
      , "hex21 w3 w2 w1 w0 = pad21 (showHex w3 \"\") ++ \"-\" ++ pad21 (showHex w2 \"\")"
      , "  ++ \"-\" ++ pad21 (showHex w1 \"\") ++ \"-\" ++ pad21 (showHex w0 \"\")"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let (w3, w2, w1, w0) = loop21 0 6364136223846793005 2862933555777941757 0 0 0 0"
      , "  putStrLn (hex21 w3 w2 w1 w0)"
      , "  putStrLn (hex21 w3 w2 w1 w0)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  let s = fromIntegral salt"
      , "      (w3, w2, w1, w0) = loop21 0 (6364136223846793005 + s) (2862933555777941757 + s) s s s s"
      , "  in return $! (fromIntegral w3 + fromIntegral w2 + fromIntegral w1 + fromIntegral w0)"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bignum-arith-show/show"
      [ GotEntry "bigshow_loop" loop21 (21, 0, 210, 2100)
      , GotEntry "bigshow" top21 (21, 1, 211, 2101)
      ]
      [mkTimedMain main21Oracle timed21 1, hexLimb21]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * Cells 22-24: sentinel-xorshift, FFI downcalls
-- ---------------------------------------------------------------------------

loop22 :: LlvmFunc
loop22 = buildFunc
  (defSpec "bigxor_loop" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 5000000)
    condBrTo done "done" "step"
    startBlock "done"
    retV i64 (arg 1)
    startBlock "step"
    s1 <- shl64 (arg 1) (c64 13)
    t1 <- xor64 (arg 1) s1
    s2 <- lshr64 t1 (c64 7)
    t2 <- xor64 t1 s2
    s3 <- shl64 t2 (c64 17)
    t3 <- xor64 t2 s3
    iXor <- add64 (arg 0) (c64 1)
    mr <- callMustTail "bigxor_loop" CCFast
      (TyFun i64 [i64, i64] False) [iXor, t3]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

top22 :: LlvmFunc
top22 = buildFunc (defSpec "bigxor" i64 []) $ do
  mr <- callGlobal "bigxor_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

main22Oracle :: B ()
main22Oracle = do
  m1 <- callGlobal "bigxor_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 1]
  printI64Ln (mustRes m1)
  m2 <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  case m2 of
    Just r2 -> printI64Ln (val r2)
    Nothing -> printI64Ln (c64 0)
  return ()

-- | Timed unit: seed-mixed xorshift start, identical trip count.
timed22 :: LlvmValue -> B LlvmValue
timed22 s = do
  x0 <- add64 (c64 1) s
  mustRes <$> callGlobal "bigxor_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, x0]

cell22 :: BenchCell
cell22 = BenchCell
  { bcBench = "bignum-arith-show"
  , bcVariant = "sentinel-t22671"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Bits (shiftL, shiftR, xor)"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "loop22 :: Word64 -> Word64 -> Word64"
      , "loop22 i x"
      , "  | i == 5000000 = x"
      , "  | otherwise ="
      , "      let x1 = x `xor` (x `shiftL` 13)"
      , "          x2 = x1 `xor` (x1 `shiftR` 7)"
      , "          x3 = x2 `xor` (x2 `shiftL` 17)"
      , "      in loop22 (i + 1) x3"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let x = loop22 0 1"
      , "  print (fromIntegral x :: Int)"
      , "  print (fromIntegral x :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  return $! fromIntegral (loop22 0 (1 + fromIntegral salt))"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bignum-arith-show/sentinel-t22671"
      [ GotEntry "bigxor_loop" loop22 (22, 0, 220, 2200)
      , GotEntry "bigxor" top22 (22, 1, 221, 2201)
      ]
      [mkTimedMain main22Oracle timed22 1]
      []
      []
  }

loop23 :: LlvmFunc
loop23 = buildFunc
  (defSpec "ffiloop_go" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 2000000)
    condBrTo done "done" "step"
    startBlock "done"
    retV i64 (arg 1)
    startBlock "step"
    m2 <- callGlobal "wo60_ffi_muladd" CCC
      (TyFun i64 [i64, i64, i64] False) [arg 1, arg 0, c64 7]
    case m2 of
      Just a2 -> do
        m3 <- callGlobal "wo60_ffi_add" CCC
          (TyFun i64 [i64, i64] False) [val a2, c64 3]
        case m3 of
          Just a3 -> do
            iFfi <- add64 (arg 0) (c64 1)
            mr <- callMustTail "ffiloop_go" CCFast
              (TyFun i64 [i64, i64] False) [iFfi, val a3]
            case mr of
              Just r -> retV i64 (val r)
              Nothing -> unreachable
          Nothing -> retV i64 (c64 0)
      Nothing -> retV i64 (c64 0)

top23 :: LlvmFunc
top23 = buildFunc (defSpec "ffiloop" i64 []) $ do
  mr <- callGlobal "ffiloop_go" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

main23Oracle :: B ()
main23Oracle = do
  m1 <- callGlobal "ffiloop_go" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  printI64Ln (mustRes m1)
  m2 <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  case m2 of
    Just r2 -> printI64Ln (val r2)
    Nothing -> printI64Ln (c64 0)
  return ()

-- | Timed unit: seed-mixed accumulator through the FFI downcall loop.
-- The opaque dylib calls defeat folding; identical trip count.
timed23 :: LlvmValue -> B LlvmValue
timed23 s = mustRes <$>
  callGlobal "ffiloop_go" CCFast (TyFun i64 [i64, i64] False) [c64 0, s]

cell23 :: BenchCell
cell23 = BenchCell
  { bcBench = "ffi-downcall-upcall"
  , bcVariant = "unsafe-downcall"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "loop23 :: Word64 -> Word64 -> Word64"
      , "loop23 i acc"
      , "  | i == 2000000 = acc"
      , "  | otherwise ="
      , "      let acc2 = acc * i + 7"
      , "          acc3 = acc2 + 3"
      , "      in loop23 (i + 1) acc3"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let acc = loop23 0 0"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral acc :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  return $! fromIntegral (loop23 0 (fromIntegral salt))"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "ffi-downcall-upcall/unsafe-downcall"
      [ GotEntry "ffiloop_go" loop23 (23, 0, 230, 2300)
      , GotEntry "ffiloop" top23 (23, 1, 231, 2301)
      ]
      [mkTimedMain main23Oracle timed23 1]
      []
      [ffiAddDecl, ffiMulAddDecl]
  }

tramp24 :: LlvmFunc
tramp24 = buildFunc
  (defSpec "ffi_tramp" i64 [(i64, []), (i64, [])]) $ do
    mm <- callGlobal "wo60_ffi_muladd" CCC
      (TyFun i64 [i64, i64, i64] False) [arg 0, arg 1, c64 7]
    case mm of
      Just m -> retV i64 (val m)
      Nothing -> retV i64 (c64 0)

loop24 :: LlvmFunc
loop24 = buildFunc
  (defSpec "safeloop" i64 [(i64, []), (i64, []), (i32, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 2000000)
    condBrTo done "done" "step"
    startBlock "done"
    retV i64 (arg 1)
    startBlock "step"
    mt <- callGlobal "ffi_tramp" CCFast
      (TyFun i64 [i64, i64] False) [arg 1, arg 0]
    case mt of
      Just t -> do
        m3 <- callGlobal "wo60_ffi_add" CCC
          (TyFun i64 [i64, i64] False) [val t, c64 3]
        case m3 of
          Just a2 -> do
            iSafe <- add64 (arg 0) (c64 1)
            mr <- callMustTail "safeloop" CCFast
              (TyFun i64 [i64, i64, i32] False) [iSafe, val a2, arg 2]
            case mr of
              Just r -> retV i64 (val r)
              Nothing -> unreachable
          Nothing -> retV i64 (c64 0)
      Nothing -> retV i64 (c64 0)

-- | Oracle body for the safe-downcall loop: slot-0 calls print the
-- accumulator directly; the GOT slot is argc-derived (0 in both modes).
main24Oracle :: B ()
main24Oracle = do
  s <- urem32 (arg 0) (c32 1)
  m1 <- callGlobal "safeloop" CCFast
    (TyFun i64 [i64, i64, i32] False) [c64 0, c64 0, s]
  printI64Ln (mustRes m1)
  m2 <- callGot 1 s CCFast
    (TyFun i64 [i64, i64, i32] False) [c64 0, c64 0, s]
  case m2 of
    Just r2 -> printI64Ln (val r2)
    Nothing -> printI64Ln (c64 0)
  return ()

-- | Timed unit: seed-mixed accumulator through the safe-downcall loop.
timed24 :: LlvmValue -> B LlvmValue
timed24 s = do
  slot <- urem32 (arg 0) (c32 1)
  mustRes <$> callGlobal "safeloop" CCFast
    (TyFun i64 [i64, i64, i32] False) [c64 0, s, slot]

cell24 :: BenchCell
cell24 = BenchCell
  { bcBench = "ffi-downcall-upcall"
  , bcVariant = "safe-downcall"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "loop24 :: Word64 -> Word64 -> Word64"
      , "loop24 i acc"
      , "  | i == 2000000 = acc"
      , "  | otherwise ="
      , "      let acc2 = acc * i + 7"
      , "          acc3 = acc2 + 3"
      , "      in loop24 (i + 1) acc3"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  let acc = loop24 0 0"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral acc :: Int)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt ="
      , "  return $! fromIntegral (loop24 0 (fromIntegral salt))"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "ffi-downcall-upcall/safe-downcall"
      [GotEntry "safeloop" loop24 (24, 0, 240, 2400)]
      [mkTimedMain main24Oracle timed24 1, tramp24]
      []
      [ffiAddDecl, ffiMulAddDecl]
  }

-- | The twelve cells of the second expanded corpus slice, in order.
benchCells2 :: [BenchCell]
benchCells2 =
  [ cell13
  , cell14
  , cell15
  , cell16
  , cell17
  , cell18
  , cell19
  , cell20
  , cell21
  , cell22
  , cell23
  , cell24
  ]
