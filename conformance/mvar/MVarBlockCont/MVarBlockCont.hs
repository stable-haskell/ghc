-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | MF17-3 / MV17-1 corpus twin: non-tail-style continuation arithmetic after
-- takeMVar# / readMVar# / putMVar# (fingerprint 105106085).
--
-- True park+wake+resume (BLOCK then registered-fiber put/take) is owned by
-- CompilerAbiCheck.mVarBlockingNonTailResume — fork# is not lowered on this tip,
-- so the single-threaded jvm_entry cannot park. Native Main.hs exercises the
-- three blocking shapes with forkIO barriers; this entry matches the fingerprint
-- on the non-blocking primop path at -O0 and -O1.
module MVarBlockCont (entry) where

import GHC.Exts

-- | Combined fingerprint: (5+100)*1e6 + (5+100)*1e3 + (85+1000) = 105106085.
entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, mTake #) ->
        case putMVar# mTake (I# 5#) s1 of
          s2 ->
            case takeMVar# mTake s2 of
              (# s3, I# t #) ->
                case newMVar# s3 of
                  (# s4, mRead #) ->
                    case putMVar# mRead (I# 5#) s4 of
                      s5 ->
                        case readMVar# mRead s5 of
                          (# s6, I# r #) ->
                            case newMVar# s6 of
                              (# s7, mPut #) ->
                                case putMVar# mPut (I# 85#) s7 of
                                  s8 ->
                                    case takeMVar# mPut s8 of
                                      (# s9, I# p #) ->
                                        (# s9
                                         , (t +# 100#) *# 1000000#
                                           +# (r +# 100#) *# 1000#
                                           +# (p +# 1000#)
                                         #)) of
    (# _, out #) -> out
