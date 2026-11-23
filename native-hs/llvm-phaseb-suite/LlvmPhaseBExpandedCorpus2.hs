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
import LlvmPhaseBExpandedCorpus (BenchCell (..))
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
  , i1
  , i32
  , i64
  , icmp32
  , icmp64
  , load64
  , memcmpDecl
  , memcpyDecl
  , mkGhcModule
  , mkMain
  , mul64
  , printI64Ln
  , printNewline
  , ptr
  , putcharCall
  , retV
  , saddOvDecl
  , sdiv64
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
              cnt1 <- add64 (arg 2) f1
              cnt2 <- add64 cnt1 f2
              iCarry <- add64 (arg 0) (c64 1)
              mr <- callMustTail self CCFast
                (TyFun i64 [i64, i64, i64] False) [iCarry, acc2, cnt2]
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

-- | Main for two value-returning entries: direct/direct/GOT/GOT prints.
mainTwo :: String -> String -> LlvmFunc
mainTwo e1 e2 = mkMain $ do
  m1 <- callGlobal e1 CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 1, c64 0, c64 0]
  case m1 of
    Just r1 -> printI64Ln (val r1)
    Nothing -> printI64Ln (c64 0)
  m2 <- callGlobal e2 CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 1, c64 0, c64 0]
  case m2 of
    Just r2 -> printI64Ln (val r2)
    Nothing -> printI64Ln (c64 0)
  g1 <- callGot 2 (c32 0) CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 1, c64 0, c64 0]
  case g1 of
    Just s1 -> printI64Ln (val s1)
    Nothing -> printI64Ln (c64 0)
  g2 <- callGot 2 (c32 1) CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 1, c64 0, c64 0]
  case g2 of
    Just s2 -> printI64Ln (val s2)
    Nothing -> printI64Ln (c64 0)
  return ()

-- | Main for printing entries: direct call then GOT-indirect call.
mainPrint :: String -> Integer -> LlvmFunc
mainPrint e slot = mkMain $ do
  _ <- callGlobal e CCFast (TyFun i64 [] False) []
  _ <- callGot 2 (c32 slot) CCFast (TyFun i64 [] False) []
  return ()

-- ---------------------------------------------------------------------------
-- * Cells 13-14: carry-overflow, integer-divmod
-- ---------------------------------------------------------------------------

carryAcc13 :: LlvmFunc
carryAcc13 =
  buildFunc
    (defSpec "carryloop_acc" i64 [(i64, []), (i64, []), (i64, [])])
    (carryLoopBody "carryloop_acc" 1)

carryCnt13 :: LlvmFunc
carryCnt13 =
  buildFunc
    (defSpec "carryloop_cnt" i64 [(i64, []), (i64, []), (i64, [])])
    (carryLoopBody "carryloop_cnt" 2)

cell13 :: BenchCell
cell13 = BenchCell
  { bcBench = "carry-overflow"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "loop13 :: Word64 -> Word64 -> Word64 -> (Word64, Word64)"
      , "loop13 i acc cnt"
      , "  | i > 10000000 = (acc, cnt)"
      , "  | otherwise ="
      , "      let s1 = 18446744073709551613 + i"
      , "          o1 = if s1 < 18446744073709551613 then 1 else 0"
      , "          s2 = 18446744073709551609 + i"
      , "          o2 = if s2 < 18446744073709551609 then 1 else 0"
      , "      in loop13 (i + 1) (acc + s1 + s2) (cnt + o1 + o2)"
      , "main :: IO ()"
      , "main = do"
      , "  let (acc, cnt) = loop13 1 0 0"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral cnt :: Int)"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral cnt :: Int)"
      ]
  , bcModule = mkGhcModule "carry-overflow/default"
      [ GotEntry "carryloop_acc" carryAcc13 (13, 0, 130, 1300)
      , GotEntry "carryloop_cnt" carryCnt13 (13, 1, 131, 1301)
      ]
      [mainTwo "carryloop_acc" "carryloop_cnt"]
      []
      [saddOvDecl, uaddOvDecl]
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
      [ "module Main (main) where"
      , "loop14 :: Int -> Int -> Int -> (Int, Int)"
      , "loop14 i acc ok"
      , "  | i > 5000000 = (acc, ok)"
      , "  | otherwise ="
      , "      let a = i * 7 + 3"
      , "          b = i + 1"
      , "          q = a `div` b"
      , "          r = a `mod` b"
      , "          ok1 = if q * b + r == a then ok + 1 else ok"
      , "      in loop14 (i + 1) (acc + q + r) ok1"
      , "main :: IO ()"
      , "main = do"
      , "  let (acc, ok) = loop14 1 0 0"
      , "  print acc"
      , "  print ok"
      , "  print acc"
      , "  print ok"
      ]
  , bcModule = mkGhcModule "integer-divmod/default"
      [ GotEntry "divloop_acc" divAcc14 (14, 0, 140, 1400)
      , GotEntry "divloop_ok" divOk14 (14, 1, 141, 1401)
      ]
      [mainTwo "divloop_acc" "divloop_ok"]
      []
      []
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

cell15 :: BenchCell
cell15 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "eq"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "pat15 :: Word64 -> Word64"
      , "pat15 i = i * 2654435761"
      , "buf15 :: [Word64]"
      , "buf15 = map pat15 [0 .. 4095]"
      , "corrupt15 :: [Word64]"
      , "corrupt15 = take 7 buf15 ++ [12345] ++ drop 8 buf15"
      , "chk15 :: Word64"
      , "chk15 = sum corrupt15"
      , "main :: IO ()"
      , "main = do"
      , "  print (1 :: Int)"
      , "  print (0 :: Int)"
      , "  print (fromIntegral chk15 :: Int)"
      , "  print (1 :: Int)"
      , "  print (0 :: Int)"
      , "  print (fromIntegral chk15 :: Int)"
      ]
  , bcModule = mkGhcModule "bytearray-compare-copy/eq"
      [ GotEntry "baceq_fillcopy" fill15 (15, 0, 150, 1500)
      , GotEntry "baceq" kernel15 (15, 1, 151, 1501)
      ]
      [mainPrint "baceq" 1, sum15]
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

cell16 :: BenchCell
cell16 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "first-diff"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "pat16 :: Word64 -> Word64"
      , "pat16 i = i * 2654435761"
      , "buf16 :: [Word64]"
      , "buf16 = map pat16 [0 .. 4095]"
      , "corrupt16 :: [Word64]"
      , "corrupt16 = take 1234 buf16 ++ [999] ++ drop 1235 buf16"
      , "first16 :: Word64"
      , "first16 = head [i | (i, x, y) <- zip3 [0 ..] buf16 corrupt16, x /= y]"
      , "chk16 :: Word64"
      , "chk16 = sum corrupt16"
      , "main :: IO ()"
      , "main = do"
      , "  print first16"
      , "  print (fromIntegral chk16 :: Int)"
      , "  print first16"
      , "  print (fromIntegral chk16 :: Int)"
      ]
  , bcModule = mkGhcModule "bytearray-compare-copy/first-diff"
      [ GotEntry "bafirst_fillcopy" fill16 (16, 0, 160, 1600)
      , GotEntry "bafirst" kernel16 (16, 1, 161, 1601)
      ]
      [mainPrint "bafirst" 1, find16, sum16]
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

cell17 :: BenchCell
cell17 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "last-diff"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "pat17 :: Word64 -> Word64"
      , "pat17 i = i * 2654435761"
      , "buf17 :: [Word64]"
      , "buf17 = map pat17 [0 .. 4095]"
      , "corrupt17 :: [Word64]"
      , "corrupt17 = take 3000 buf17 ++ [777] ++ drop 3001 buf17"
      , "last17 :: Word64"
      , "last17 = last [i | (i, x, y) <- zip3 [0 ..] buf17 corrupt17, x /= y]"
      , "chk17 :: Word64"
      , "chk17 = sum corrupt17"
      , "main :: IO ()"
      , "main = do"
      , "  print last17"
      , "  print (fromIntegral chk17 :: Int)"
      , "  print last17"
      , "  print (fromIntegral chk17 :: Int)"
      ]
  , bcModule = mkGhcModule "bytearray-compare-copy/last-diff"
      [ GotEntry "blast_fillcopy" fill17 (17, 0, 170, 1700)
      , GotEntry "blast" kernel17 (17, 1, 171, 1701)
      ]
      [mainPrint "blast" 1, find17, sum17]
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

cell18 :: BenchCell
cell18 = BenchCell
  { bcBench = "bytearray-compare-copy"
  , bcVariant = "copy"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "pat18 :: Word64 -> Word64"
      , "pat18 i = i * 2654435761"
      , "buf18 :: [Word64]"
      , "buf18 = map pat18 [0 .. 4095]"
      , "chk18 :: Word64"
      , "chk18 = sum buf18"
      , "main :: IO ()"
      , "main = do"
      , "  print (fromIntegral chk18 :: Int)"
      , "  print (fromIntegral chk18 :: Int)"
      ]
  , bcModule = mkGhcModule "bytearray-compare-copy/copy"
      [ GotEntry "bacopy_fill" fill18 (18, 0, 180, 1800)
      , GotEntry "bacopy" kernel18 (18, 1, 181, 1801)
      ]
      [mainPrint "bacopy" 1, sum18]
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

cell19 :: BenchCell
cell19 = BenchCell
  { bcBench = "addr-scan-copy"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "pat19 :: Word64 -> Word64"
      , "pat19 i = i * 2654435761"
      , "buf19 :: [Word64]"
      , "buf19 = map pat19 [0 .. 4095]"
      , "strided19 :: Word64"
      , "strided19 = sum [w | (i, w) <- zip [0 ..] buf19, i `mod` (8 :: Integer) == 0]"
      , "chk19 :: Word64"
      , "chk19 = sum buf19"
      , "main :: IO ()"
      , "main = do"
      , "  print (fromIntegral strided19 :: Int)"
      , "  print (fromIntegral chk19 :: Int)"
      , "  print (fromIntegral strided19 :: Int)"
      , "  print (fromIntegral chk19 :: Int)"
      ]
  , bcModule = mkGhcModule "addr-scan-copy/default"
      [ GotEntry "bascan_fillcopy" fill19 (19, 0, 190, 1900)
      , GotEntry "bascan" kernel19 (19, 1, 191, 1901)
      ]
      [mainPrint "bascan" 1, scan19, sum19]
      []
      [memcpyDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cells 20-21: bignum-arith-show (arith, show)
-- ---------------------------------------------------------------------------

loop20 :: LlvmFunc
loop20 = buildFunc
  (defSpec "bigarith_loop" i64
    [(i64, []), (i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 5000000)
    condBrTo done "done" "step"
    startBlock "done"
    printI64Ln (arg 1)
    printI64Ln (arg 2)
    printI64Ln (arg 3)
    printI64Ln (arg 4)
    retV i64 (c64 0)
    startBlock "step"
    n0 <- add64 (arg 1) (arg 2)
    n1 <- add64 (arg 2) (arg 3)
    n2 <- add64 (arg 3) (arg 4)
    n3 <- add64 (arg 4) n0
    m0 <- mul64 n0 (c64 3)
    m1 <- mul64 n1 (c64 5)
    m2 <- mul64 n2 (c64 7)
    m3 <- mul64 n3 (c64 11)
    iArith <- add64 (arg 0) (c64 1)
    mr <- callMustTail "bigarith_loop" CCFast
      (TyFun i64 [i64, i64, i64, i64, i64] False) [iArith, m0, m1, m2, m3]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

top20 :: LlvmFunc
top20 = buildFunc (defSpec "bigarith" i64 []) $ do
  mr <- callGlobal "bigarith_loop" CCFast
    (TyFun i64 [i64, i64, i64, i64, i64] False)
    [c64 0, c64 1, c64 2, c64 3, c64 4]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

main20 :: LlvmFunc
main20 = mkMain $ do
  _ <- callGlobal "bigarith_loop" CCFast
    (TyFun i64 [i64, i64, i64, i64, i64] False)
    [c64 0, c64 1, c64 2, c64 3, c64 4]
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

cell20 :: BenchCell
cell20 = BenchCell
  { bcBench = "bignum-arith-show"
  , bcVariant = "arith"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "loop20 :: Word64 -> Word64 -> Word64 -> Word64 -> Word64"
      , "  -> (Word64, Word64, Word64, Word64)"
      , "loop20 i l0 l1 l2 l3"
      , "  | i == 5000000 = (l0, l1, l2, l3)"
      , "  | otherwise ="
      , "      let a0 = l0 + l1"
      , "          a1 = l1 + l2"
      , "          a2 = l2 + l3"
      , "          a3 = l3 + a0"
      , "      in loop20 (i + 1) (a0 * 3) (a1 * 5) (a2 * 7) (a3 * 11)"
      , "main :: IO ()"
      , "main = do"
      , "  let (l0, l1, l2, l3) = loop20 0 1 2 3 4"
      , "      outs = map (fromIntegral :: Word64 -> Int) [l0, l1, l2, l3]"
      , "  mapM_ print outs"
      , "  mapM_ print outs"
      ]
  , bcModule = mkGhcModule "bignum-arith-show/arith"
      [ GotEntry "bigarith_loop" loop20 (20, 0, 200, 2000)
      , GotEntry "bigarith" top20 (20, 1, 201, 2001)
      ]
      [main20]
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

loop21 :: LlvmFunc
loop21 = buildFunc
  (defSpec "bigshow_loop" i64
    [(i64, []), (i64, []), (i64, []), (i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 2000000)
    condBrTo done "done" "step"
    startBlock "done"
    _ <- callGlobal "hexlimb" CCFast
      (TyFun i64 [i64, i64] False) [arg 6, c64 15]
    putcharCall (c32 45)
    _ <- callGlobal "hexlimb" CCFast
      (TyFun i64 [i64, i64] False) [arg 5, c64 15]
    putcharCall (c32 45)
    _ <- callGlobal "hexlimb" CCFast
      (TyFun i64 [i64, i64] False) [arg 4, c64 15]
    putcharCall (c32 45)
    _ <- callGlobal "hexlimb" CCFast
      (TyFun i64 [i64, i64] False) [arg 3, c64 15]
    printNewline
    retV i64 (c64 0)
    startBlock "step"
    mres <- mul128 (arg 1) (c64 1442695040888963407)
    case mres of
      (m1, m0) -> do
        nres <- mul128 (arg 2) (c64 3242171522198986857)
        case nres of
          (n1, n0) -> do
            r0n <- add64 (arg 3) m0
            r1n <- add64 (arg 4) m1
            r2n <- add64 (arg 5) n0
            r3n <- add64 (arg 6) n1
            a0n <- add64 (arg 1) (c64 1)
            iShow <- add64 (arg 0) (c64 1)
            mr <- callMustTail "bigshow_loop" CCFast
              (TyFun i64 [i64, i64, i64, i64, i64, i64, i64] False)
              [iShow, a0n, arg 2, r0n, r1n, r2n, r3n]
            case mr of
              Just r -> retV i64 (val r)
              Nothing -> unreachable

top21 :: LlvmFunc
top21 = buildFunc (defSpec "bigshow" i64 []) $ do
  mr <- callGlobal "bigshow_loop" CCFast
    (TyFun i64 [i64, i64, i64, i64, i64, i64, i64] False)
    [c64 0, c64 6364136223846793005, c64 2862933555777941757
    , c64 0, c64 0, c64 0, c64 0
    ]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

main21 :: LlvmFunc
main21 = mkMain $ do
  _ <- callGlobal "bigshow_loop" CCFast
    (TyFun i64 [i64, i64, i64, i64, i64, i64, i64] False)
    [c64 0, c64 6364136223846793005, c64 2862933555777941757
    , c64 0, c64 0, c64 0, c64 0
    ]
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

cell21 :: BenchCell
cell21 = BenchCell
  { bcBench = "bignum-arith-show"
  , bcVariant = "show"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Bits (shiftL, shiftR, (.&.))"
      , "import Data.Word (Word64)"
      , "import Numeric (showHex)"
      , "mul21 :: Word64 -> Word64 -> (Word64, Word64)"
      , "mul21 a b ="
      , "  let alo = a .&. 4294967295"
      , "      ahi = a `shiftR` 32"
      , "      blo = b .&. 4294967295"
      , "      bhi = b `shiftR` 32"
      , "      p0 = alo * blo"
      , "      p1 = ahi * blo"
      , "      p2 = alo * bhi"
      , "      p3 = ahi * bhi"
      , "      mid = p1 + p2"
      , "      c1 = if mid < p1 then 1 else 0"
      , "      m0 = p0 + (mid `shiftL` 32)"
      , "      c2 = if m0 < p0 then 1 else 0"
      , "      m1 = p3 + (mid `shiftR` 32) + (c1 `shiftL` 32) + c2"
      , "  in (m1, m0)"
      , "loop21 :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64"
      , "  -> (Word64, Word64, Word64, Word64)"
      , "loop21 i a0 a1 r0 r1 r2 r3"
      , "  | i == 2000000 = (r3, r2, r1, r0)"
      , "  | otherwise ="
      , "      let (m1, m0) = mul21 a0 1442695040888963407"
      , "          (n1, n0) = mul21 a1 3242171522198986857"
      , "      in loop21 (i + 1) (a0 + 1) a1 (r0 + m0) (r1 + m1) (r2 + n0) (r3 + n1)"
      , "pad21 :: String -> String"
      , "pad21 s = replicate (16 - length s) '0' ++ s"
      , "hex21 :: Word64 -> Word64 -> Word64 -> Word64 -> String"
      , "hex21 w3 w2 w1 w0 = pad21 (showHex w3 \"\") ++ \"-\" ++ pad21 (showHex w2 \"\")"
      , "  ++ \"-\" ++ pad21 (showHex w1 \"\") ++ \"-\" ++ pad21 (showHex w0 \"\")"
      , "main :: IO ()"
      , "main = do"
      , "  let (w3, w2, w1, w0) = loop21 0 6364136223846793005 2862933555777941757 0 0 0 0"
      , "  putStrLn (hex21 w3 w2 w1 w0)"
      , "  putStrLn (hex21 w3 w2 w1 w0)"
      ]
  , bcModule = mkGhcModule "bignum-arith-show/show"
      [ GotEntry "bigshow_loop" loop21 (21, 0, 210, 2100)
      , GotEntry "bigshow" top21 (21, 1, 211, 2101)
      ]
      [main21, hexLimb21]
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
    printI64Ln (arg 1)
    retV i64 (c64 0)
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

main22 :: LlvmFunc
main22 = mkMain $ do
  _ <- callGlobal "bigxor_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 1]
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

cell22 :: BenchCell
cell22 = BenchCell
  { bcBench = "bignum-arith-show"
  , bcVariant = "sentinel-t22671"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Bits (shiftL, shiftR, xor)"
      , "import Data.Word (Word64)"
      , "loop22 :: Word64 -> Word64 -> Word64"
      , "loop22 i x"
      , "  | i == 5000000 = x"
      , "  | otherwise ="
      , "      let x1 = x `xor` (x `shiftL` 13)"
      , "          x2 = x1 `xor` (x1 `shiftR` 7)"
      , "          x3 = x2 `xor` (x2 `shiftL` 17)"
      , "      in loop22 (i + 1) x3"
      , "main :: IO ()"
      , "main = do"
      , "  let x = loop22 0 1"
      , "  print (fromIntegral x :: Int)"
      , "  print (fromIntegral x :: Int)"
      ]
  , bcModule = mkGhcModule "bignum-arith-show/sentinel-t22671"
      [ GotEntry "bigxor_loop" loop22 (22, 0, 220, 2200)
      , GotEntry "bigxor" top22 (22, 1, 221, 2201)
      ]
      [main22]
      []
      []
  }

loop23 :: LlvmFunc
loop23 = buildFunc
  (defSpec "ffiloop_go" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 2000000)
    condBrTo done "done" "step"
    startBlock "done"
    printI64Ln (arg 1)
    retV i64 (c64 0)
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

main23 :: LlvmFunc
main23 = mkMain $ do
  _ <- callGlobal "ffiloop_go" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

cell23 :: BenchCell
cell23 = BenchCell
  { bcBench = "ffi-downcall-upcall"
  , bcVariant = "unsafe-downcall"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "loop23 :: Word64 -> Word64 -> Word64"
      , "loop23 i acc"
      , "  | i == 2000000 = acc"
      , "  | otherwise ="
      , "      let acc2 = acc * i + 7"
      , "          acc3 = acc2 + 3"
      , "      in loop23 (i + 1) acc3"
      , "main :: IO ()"
      , "main = do"
      , "  let acc = loop23 0 0"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral acc :: Int)"
      ]
  , bcModule = mkGhcModule "ffi-downcall-upcall/unsafe-downcall"
      [ GotEntry "ffiloop_go" loop23 (23, 0, 230, 2300)
      , GotEntry "ffiloop" top23 (23, 1, 231, 2301)
      ]
      [main23]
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
    printI64Ln (arg 1)
    retV i64 (c64 0)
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

main24 :: LlvmFunc
main24 = mkMain $ do
  s <- urem32 (arg 0) (c32 1)
  _ <- callGlobal "safeloop" CCFast
    (TyFun i64 [i64, i64, i32] False) [c64 0, c64 0, s]
  _ <- callGot 1 s CCFast
    (TyFun i64 [i64, i64, i32] False) [c64 0, c64 0, s]
  return ()

cell24 :: BenchCell
cell24 = BenchCell
  { bcBench = "ffi-downcall-upcall"
  , bcVariant = "safe-downcall"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "loop24 :: Word64 -> Word64 -> Word64"
      , "loop24 i acc"
      , "  | i == 2000000 = acc"
      , "  | otherwise ="
      , "      let acc2 = acc * i + 7"
      , "          acc3 = acc2 + 3"
      , "      in loop24 (i + 1) acc3"
      , "main :: IO ()"
      , "main = do"
      , "  let acc = loop24 0 0"
      , "  print (fromIntegral acc :: Int)"
      , "  print (fromIntegral acc :: Int)"
      ]
  , bcModule = mkGhcModule "ffi-downcall-upcall/safe-downcall"
      [GotEntry "safeloop" loop24 (24, 0, 240, 2400)]
      [main24, tramp24]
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
