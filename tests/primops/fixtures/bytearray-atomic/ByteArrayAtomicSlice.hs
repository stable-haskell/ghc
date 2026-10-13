-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module ByteArrayAtomicSlice (heapEntry, pinnedEntry) where

import GHC.Exts

-- Keep every atomic result live and compare each witness/value separately.
{-# NOINLINE exercise #-}
exercise :: MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, Int# #)
exercise array s0 = case writeIntArray# array 0# 41# s0 of
  s1 -> case writeInt32Array# array 1# (intToInt32# 0#) s1 of
    s2 -> case writeInt64Array# array 2# (intToInt64# 0#) s2 of
      s3 -> case atomicWriteIntArray# array 0# 0# s3 of
        s4 -> case atomicReadIntArray# array 0# s4 of
          (# s5, initial #) -> case casIntArray# array 0# initial 17# s5 of
            (# s6, casWitness #) -> case casIntArray# array 0# 99# 18# s6 of
              (# s7, failedCasWitness #) -> case fetchAddIntArray# array 0# 0x7fffffffffffffff# s7 of
                (# s8, oldAdd #) -> case fetchSubIntArray# array 0# 1# s8 of
                  (# s9, oldSub #) -> case fetchAndIntArray# array 0# 0x7fffffffffffffff# s9 of
                    (# s10, oldAnd #) -> case fetchOrIntArray# array 0#
                        (-9223372036854775807# -# 1#) s10 of
                      (# s11, oldOr #) -> case fetchXorIntArray# array 0#
                          (-9223372036854775807# -# 1#) s11 of
                        (# s12, oldXor #) -> case casInt32Array# array 1#
                            (intToInt32# 0#) (intToInt32# (-2147483648#)) s12 of
                          (# s13, witness32 #) -> case casInt32Array# array 1#
                              (intToInt32# (-2147483648#)) (intToInt32# 0#) s13 of
                            (# s14, value32Witness #) -> case casInt64Array# array 2#
                                (intToInt64# 0#) (intToInt64# (-9223372036854775807# -# 1#)) s14 of
                              (# s15, witness64 #) -> case atomicReadIntArray# array 2# s15 of
                                (# s16, value64 #) -> case touch# array s16 of
                                  s17 ->
                                    let min64 = -9223372036854775807# -# 1#
                                        afterAdd = 0x7fffffffffffffff# +# 17#
                                        afterSub = 0x7fffffffffffffff# +# 16#
                                        checks = (initial ==# 0#)
                                          *# (casWitness ==# 0#)
                                          *# (failedCasWitness ==# 17#)
                                          *# (oldAdd ==# 17#)
                                          *# (oldSub ==# afterAdd)
                                          *# (oldAnd ==# afterSub)
                                          *# (oldOr ==# 15#)
                                          *# (oldXor ==# afterSub)
                                          *# (int32ToInt# witness32 ==# 0#)
                                          *# (int32ToInt# value32Witness ==# (-2147483648#))
                                          *# (int64ToInt# witness64 ==# 0#)
                                          *# (value64 ==# min64)
                                    in (# s17, checks #)

{-# NOINLINE heapEntry #-}
heapEntry :: Int# -> Int#
heapEntry salt = runRW# (\s0 -> case newByteArray# 24# s0 of
  (# s1, array #) -> case exercise array s1 of
    (# s2, result #) -> case touch# array s2 of
      _ -> result *# (salt ==# 101#))

{-# NOINLINE pinnedEntry #-}
pinnedEntry :: Int# -> Int#
pinnedEntry salt = runRW# (\s0 -> case newPinnedByteArray# 24# s0 of
  (# s1, array #) -> case exercise array s1 of
    (# s2, result #) -> case touch# array s2 of
      _ -> result *# (salt ==# 101#))
