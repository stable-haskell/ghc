-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | HELLO-STABLENAME pre/post-eval split differential: naming the thunk
-- before evaluation differs from naming it after (@makeStableName@ may
-- return a different name after evaluation; GHC.Internal.StableName).
-- Level divergence is the pin: -O0 prints 11 (pre and post differ on
-- both the pointer and int paths), -O1 prints 0 (GHC evaluates @t@
-- before the first naming, so both namings agree). The JVM follows the
-- same STG, so it prints 11/0 too: exact parity on an
-- optimizer-dependent shape, both levels. The RTS side of the split is
-- pinned by the sname-ind-preeval-differs MemCheck case.
module StabEval (entry) where
import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> [Int] -> [Int]
mk a rest = I# a : rest
entry :: Int# -> Int#
entry n =
  let t = mk n []
  in case makeStableName# t realWorld# of
       (# s0#, snPre #) ->
         case t of
           (_ : _) ->
             case makeStableName# t s0# of
               (# _, snPost #) ->
                 let eqPtr = reallyUnsafePtrEquality# snPre snPost
                     eqInt = stableNameToInt# snPre ==# stableNameToInt# snPost
                 in (1# -# eqPtr) *# 10# +# (1# -# eqInt)
           [] -> -1#
