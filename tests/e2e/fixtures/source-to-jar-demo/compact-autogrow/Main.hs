-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Compact-autogrow predicates through the real primops (the NOINLINE
-- discipline of the compact-region/compact-graph fixtures):
-- NOINLINE helpers plus literal sizes keep every primop a runtime
-- call at -O0 and -O1. Graphs are as-pattern-bound post-case so no
-- thunk reaches a copy or membership test. This slice drives
-- auto-growth: compactAdd#, compactAddWithSharing#, compactContains#,
-- and compactSize# over evaluated constructor graphs that exceed the
-- first group's usable capacity. compactNew# appears only as region
-- scaffolding (new0). Block walks, import allocation, fixup, thunks,
-- cycles, static elision beyond End, and serialization are out of
-- this slice.
data Chain = End | Node Int# Chain
data Wide = Wide Int# Int# Int# Int# Int# Int# Int#

{-# NOINLINE mkChain #-}
mkChain :: Int# -> Chain
mkChain n = case n ==# 0# of
  1# -> End
  _ -> case mkChain (n -# 1#) of
    t@End -> Node n t
    t@(Node _ _) -> Node n t

{-# NOINLINE chainLen #-}
chainLen :: Chain -> Int#
chainLen c = case c of
  End -> 0#
  Node _ t -> 1# +# chainLen t

{-# NOINLINE chainSum #-}
chainSum :: Chain -> Int#
chainSum c = case c of
  End -> 0#
  Node n t -> n +# chainSum t

{-# NOINLINE mkWide #-}
mkWide :: Int# -> Wide
mkWide n = Wide n (n +# 1#) (n +# 2#) (n +# 3#) (n +# 4#) (n +# 5#) (n +# 6#)

-- Single Wide add in State# form (Compact# is an explicit parameter,
-- never bound from IO since it is unlifted).
{-# NOINLINE addOneWideS #-}
addOneWideS :: Compact# -> Int# -> State# RealWorld -> (# State# RealWorld, Wide #)
addOneWideS c n s0 = case mkWide n of
  w@(Wide _ _ _ _ _ _ _) -> case compactAdd# c w s0 of
    (# s1, cp #) -> (# s1, cp #)

-- Sequential Wide adds [lo..hi] in State# form.
{-# NOINLINE addWideRangeS #-}
addWideRangeS :: Compact# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, () #)
addWideRangeS c lo hi s0 = case lo ==# hi of
  1# -> case addOneWideS c lo s0 of
    (# s1, _ #) -> (# s1, () #)
  _ -> case addOneWideS c lo s0 of
    (# s1, _ #) -> addWideRangeS c (lo +# 1#) hi s1

-- Fit leg: Chain166 (498 words) in a fresh new0 region, no growth.
-- Returns (size, len, sum, copy member, original outside).
{-# NOINLINE fit166Bits #-}
fit166Bits :: IO (Int, Int, Int, Int, Int)
fit166Bits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkChain 166# of
      root@(Node _ _) ->
        case compactAdd# c root s1 of
          (# s2, cp #) -> case cp of
            cp@(Node _ _) ->
              case compactSize# c s2 of
                (# s3, w #) -> case compactContains# c cp s3 of
                  (# s4, b1 #) -> case compactContains# c root s4 of
                    (# s5, b2 #) ->
                      (# s5, (I# (word2Int# w), I# (chainLen cp), I# (chainSum cp), I# b1, I# b2) #)

-- Growth leg via add: Chain167 (501 words) needs a second group.
{-# NOINLINE grow167Bits #-}
grow167Bits :: IO (Int, Int, Int, Int, Int)
grow167Bits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkChain 167# of
      root@(Node _ _) ->
        case compactAdd# c root s1 of
          (# s2, cp #) -> case cp of
            cp@(Node _ _) ->
              case compactSize# c s2 of
                (# s3, w #) -> case compactContains# c cp s3 of
                  (# s4, b1 #) -> case compactContains# c root s4 of
                    (# s5, b2 #) ->
                      (# s5, (I# (word2Int# w), I# (chainLen cp), I# (chainSum cp), I# b1, I# b2) #)

-- Growth leg via sharing: Chain200 (600 words) needs a second group.
{-# NOINLINE grow200Bits #-}
grow200Bits :: IO (Int, Int, Int, Int, Int)
grow200Bits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkChain 200# of
      root@(Node _ _) ->
        case compactAddWithSharing# c root s1 of
          (# s2, cp #) -> case cp of
            cp@(Node _ _) ->
              case compactSize# c s2 of
                (# s3, w #) -> case compactContains# c cp s3 of
                  (# s4, b1 #) -> case compactContains# c root s4 of
                    (# s5, b2 #) ->
                      (# s5, (I# (word2Int# w), I# (chainLen cp), I# (chainSum cp), I# b1, I# b2) #)

-- Fragmentation leg: 125 sequential fresh Wides (8 words each) fill
-- two groups (62 + 63); the 126th needs a third. Returns (size125,
-- size126, last-copy fields equal).
{-# NOINLINE fragBits #-}
fragBits :: IO (Int, Int, Int)
fragBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case addWideRangeS c 1# 125# s1 of
    (# s2, _ #) -> case compactSize# c s2 of
      (# s3, w1 #) -> case addOneWideS c 126# s3 of
        (# s4, cp #) -> case cp of
          cp@(Wide a b d e f g h) -> case compactSize# c s4 of
            (# s5, w2 #) ->
              (# s5, (I# (word2Int# w1), I# (word2Int# w2), I# (wideOk a b d e f g h)) #)

-- Last Wide copy fields equal mkWide 126#: 126..132.
{-# NOINLINE wideOk #-}
wideOk :: Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
wideOk a b d e f g h = case a ==# 126# of
  0# -> 0#
  _ -> case b ==# 127# of
    0# -> 0#
    _ -> case d ==# 128# of
      0# -> 0#
      _ -> case e ==# 129# of
        0# -> 0#
        _ -> case f ==# 130# of
          0# -> 0#
          _ -> case g ==# 131# of
            0# -> 0#
            _ -> case h ==# 132# of
              0# -> 0#
              _ -> 1#

main :: IO ()
main = do
  (sFit, lFit, sumFit, mFitCp, mFitOrig) <- fit166Bits
  (sGrow, lGrow, sumGrow, mGrowCp, mGrowOrig) <- grow167Bits
  (sShare, lShare, sumShare, mShareCp, mShareOrig) <- grow200Bits
  (sFrag125, sFrag126, wOk) <- fragBits
  -- Pinned autogrow values derived from the native header model
  -- (104B first / 24B later): fit stays 4096, growth legs reach 8192,
  -- fragmentation reaches 8192 then 12288; copies equal originals with
  -- membership 1 inside and 0 outside. Each failed predicate has a
  -- distinct error label and must fail the run.
  if sFit /= 4096
    then error "a:fit166-size"
    else if lFit /= 166
      then error "a:fit166-len"
      else if sumFit /= 13861
        then error "a:fit166-sum"
        else if mFitCp /= 1
          then error "a:fit166-contains"
          else if mFitOrig /= 0
            then error "a:fit166-original-outside"
            else if sGrow /= 8192
              then error "a:grow167-size"
              else if lGrow /= 167
                then error "a:grow167-len"
                else if sumGrow /= 14028
                  then error "a:grow167-sum"
                  else if mGrowCp /= 1
                    then error "a:grow167-contains"
                    else if mGrowOrig /= 0
                      then error "a:grow167-original-outside"
                      else if sShare /= 8192
                        then error "a:grow200-size"
                        else if lShare /= 200
                          then error "a:grow200-len"
                          else if sumShare /= 20100
                            then error "a:grow200-sum"
                            else if mShareCp /= 1
                              then error "a:grow200-contains"
                              else if mShareOrig /= 0
                                then error "a:grow200-original-outside"
                                else if sFrag125 /= 8192
                                  then error "a:frag125-size"
                                  else if sFrag126 /= 12288
                                    then error "a:frag126-size"
                                    else if wOk /= 1
                                      then error "a:frag-wide-equal"
                                      else putStrLn "compact-autogrow:ok"
