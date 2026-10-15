-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Compiled entry corpus for the fdReady compiled-Haskell proof.
--
-- STATUS: source-only; native oracle capture + JVM differential owned by
-- Main. fdReady is a C symbol (GHC RTS inputReady.c), NOT a primop: the
-- same foreign imports below resolve natively against the pinned GHC RTS
-- and on the JVM through the normal Main.compile+Linker path.
--
-- Foreign-shape precedent is StrerrorEntry (foreign import ccall with
-- explicit State# threading through the IO constructor); dispatch-shape
-- precedent is FdWaitEntry (Int# selector -> Int# row). CBool/Int64 call
-- sites use plain 0/1 literals exactly like the committed device-v3
-- ProbePoll precedent.
--
-- Arm table (frozen-spec prediction; the native capture is truth):
--
-- * 0 : unsafe ready pipe read-end, msecs 0 -> 1
-- * 1 : unsafe empty pipe read-end, msecs 0 -> 0
-- * 2 : unsafe closed fd, msecs 0 -> -1
-- * 3 : unsafe errno after closed-fd poll -> 9 (EBADF)
-- * 4 : unsafe EOF pipe read-end, msecs 0 -> 1
-- * 5 : unsafe pipe write-end ready, msecs 0 -> 1
-- * 6 : unsafe empty pipe read-end, isSock 1, msecs 0 -> 0
-- * 7 : safe ready pipe read-end, msecs 0 -> 1
-- * 8 : safe empty pipe read-end, msecs 0 -> 0
-- * 9 : safe closed fd, msecs 0 -> -1
-- * 10: safe errno after closed-fd poll -> 9 (EBADF)
-- * 11: safe EOF pipe read-end, msecs 0 -> 1
-- * 12: safe empty pipe read-end, msecs 25, no writer -> 0
-- * 13: safe empty pipe read-end + forked immediate writer, msecs 500 -> 1
-- * 14: safe empty pipe read-end, isSock 1, msecs 0 -> 0
-- * 15: default probe -> 987654321
--
-- Every arm builds and closes its own pipe, so no ambient-fd state leaks
-- between rows; every unsafe poll uses msecs 0 and every safe wait is
-- bounded. Never an unbounded wait in the oracle. Negative-fd,
-- infinite-wait, unpollable-node, and async-cancel cells are
-- runtime-spec statements pinned in Main-owned lanes, not fixture arms.
module FdReadyEntry (entry) where

import Data.Int (Int64)
import Foreign.C.Types (CBool, CChar, CInt (CInt), CSize, CSsize)
import Foreign.Ptr (Ptr (Ptr))
import GHC.Exts
import GHC.Int (Int32 (I32#))
import GHC.Internal.Foreign.C.Error (Errno (Errno), getErrno)
import GHC.IO (IO (IO))

-- Frozen row (authoritative task spec): ccall/static/function, label
-- fdReady, args [int32 fd, word8 write, int64 msecs, word8 isSock,
-- void#] -> int32. The trailing void# element is the State# threading
-- via IO, not a fifth C argument; the C signature is
-- @int fdReady(int fd, bool write, int64_t msecs, bool isSock)@
-- (ADR 0015 allowlist). Import spelling mirrors the committed
-- device-v3 ProbePoll precedent.
foreign import ccall unsafe "fdReady" c_fdReady_unsafe
  :: CInt -> CBool -> Int64 -> CBool -> IO CInt
foreign import ccall safe "fdReady" c_fdReady_safe
  :: CInt -> CBool -> Int64 -> CBool -> IO CInt

-- Pipe scaffolding (POSIX unistd.h, lifted signatures in the strerror
-- row shape; JVM rows owned by Main).
foreign import capi unsafe "unistd.h pipe" c_pipe :: Ptr CInt -> IO CInt
foreign import capi unsafe "unistd.h write" c_write
  :: CInt -> Ptr CChar -> CSize -> IO CSsize
foreign import capi unsafe "unistd.h close" c_close :: CInt -> IO CInt

{-# NOINLINE fdArg #-}
fdArg :: Int# -> CInt
fdArg fd = CInt (I32# (intToInt32# fd))

-- | Create a pipe; returns the read-end and write-end fds. The out
-- cell is a pinned byte array (PinnedContents precedent), read back as
-- two Int32 lanes (VecIntDiv precedent).
{-# NOINLINE openPipe #-}
openPipe :: State# RealWorld -> (# State# RealWorld, Int#, Int# #)
openPipe s0 =
  case newPinnedByteArray# 8# s0 of
    (# s1, cell #) ->
      case mutableByteArrayContents# cell of
        addr -> case c_pipe (Ptr addr) of
          IO runPipe -> case runPipe s1 of
            (# s2, _rc #) ->
              case readInt32Array# cell 0# s2 of
                (# s3, r32 #) -> case readInt32Array# cell 1# s3 of
                  (# s4, w32 #) -> (# s4, int32ToInt# r32, int32ToInt# w32 #)

-- | Poll one fd through the chosen leg (0# unsafe, otherwise safe);
-- returns the tri-state Int# (1 ready / 0 timeout / -1 failure).
{-# NOINLINE poll #-}
poll :: Int# -> CInt -> CBool -> Int64 -> CBool -> State# RealWorld
     -> (# State# RealWorld, Int# #)
poll safe fd write msecs isSock s0 = case safe of
  0# -> case c_fdReady_unsafe fd write msecs isSock of
    IO run -> case run s0 of
      (# s1, CInt (I32# rc) #) -> (# s1, int32ToInt# rc #)
  _ -> case c_fdReady_safe fd write msecs isSock of
    IO run -> case run s0 of
      (# s1, CInt (I32# rc) #) -> (# s1, int32ToInt# rc #)

{-# NOINLINE closeFd #-}
closeFd :: Int# -> State# RealWorld -> State# RealWorld
closeFd fd s0 = case c_close (fdArg fd) of
  IO run -> case run s0 of
    (# s1, _rc #) -> s1

-- | Write one byte so the read end observes readiness.
{-# NOINLINE primePipe #-}
primePipe :: Int# -> State# RealWorld -> State# RealWorld
primePipe wfd s0 = case c_write (fdArg wfd) (Ptr "x"#) 1 of
  IO run -> case run s0 of
    (# s1, _n #) -> s1

-- | errno immediately after the failing poll (ProbePoll precedent).
{-# NOINLINE readErrno #-}
readErrno :: State# RealWorld -> (# State# RealWorld, Int# #)
readErrno s0 = case getErrno of
  IO run -> case run s0 of
    (# s1, Errno (CInt (I32# e)) #) -> (# s1, int32ToInt# e #)

-- | Arm-13 writer: one immediate byte, then exit. No sleep, so the
-- parent's 500ms safe budget observes readiness deterministically.
{-# NOINLINE writerChild #-}
writerChild :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
writerChild wfd s0 = case primePipe wfd s0 of
  s1 -> (# s1, 0# #)

{-# NOINLINE armReadyUnsafe #-}
armReadyUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armReadyUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case primePipe w s1 of
    s2 -> case poll 0# (fdArg r) 0 0 0 s2 of
      (# s3, rc #) -> case closeFd r s3 of
        s4 -> case closeFd w s4 of
          s5 -> (# s5, rc #)

{-# NOINLINE armEmptyUnsafe #-}
armEmptyUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armEmptyUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case poll 0# (fdArg r) 0 0 0 s1 of
    (# s2, rc #) -> case closeFd r s2 of
      s3 -> case closeFd w s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armClosedUnsafe #-}
armClosedUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armClosedUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case closeFd r s1 of
    s2 -> case closeFd w s2 of
      s3 -> case poll 0# (fdArg r) 0 0 0 s3 of
        (# s4, rc #) -> (# s4, rc #)

{-# NOINLINE armErrnoUnsafe #-}
armErrnoUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armErrnoUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case closeFd r s1 of
    s2 -> case closeFd w s2 of
      s3 -> case poll 0# (fdArg r) 0 0 0 s3 of
        (# s4, _rc #) -> case readErrno s4 of
          (# s5, e #) -> (# s5, e #)

{-# NOINLINE armEofUnsafe #-}
armEofUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armEofUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case closeFd w s1 of
    s2 -> case poll 0# (fdArg r) 0 0 0 s2 of
      (# s3, rc #) -> case closeFd r s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armWriteUnsafe #-}
armWriteUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armWriteUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case poll 0# (fdArg w) 1 0 0 s1 of
    (# s2, rc #) -> case closeFd r s2 of
      s3 -> case closeFd w s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armIsSockUnsafe #-}
armIsSockUnsafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armIsSockUnsafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case poll 0# (fdArg r) 0 0 1 s1 of
    (# s2, rc #) -> case closeFd r s2 of
      s3 -> case closeFd w s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armReadySafe #-}
armReadySafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armReadySafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case primePipe w s1 of
    s2 -> case poll 1# (fdArg r) 0 0 0 s2 of
      (# s3, rc #) -> case closeFd r s3 of
        s4 -> case closeFd w s4 of
          s5 -> (# s5, rc #)

{-# NOINLINE armEmptySafe #-}
armEmptySafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armEmptySafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case poll 1# (fdArg r) 0 0 0 s1 of
    (# s2, rc #) -> case closeFd r s2 of
      s3 -> case closeFd w s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armClosedSafe #-}
armClosedSafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armClosedSafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case closeFd r s1 of
    s2 -> case closeFd w s2 of
      s3 -> case poll 1# (fdArg r) 0 0 0 s3 of
        (# s4, rc #) -> (# s4, rc #)

{-# NOINLINE armErrnoSafe #-}
armErrnoSafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armErrnoSafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case closeFd r s1 of
    s2 -> case closeFd w s2 of
      s3 -> case poll 1# (fdArg r) 0 0 0 s3 of
        (# s4, _rc #) -> case readErrno s4 of
          (# s5, e #) -> (# s5, e #)

{-# NOINLINE armEofSafe #-}
armEofSafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armEofSafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case closeFd w s1 of
    s2 -> case poll 1# (fdArg r) 0 0 0 s2 of
      (# s3, rc #) -> case closeFd r s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armTimeoutSafe #-}
armTimeoutSafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armTimeoutSafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case poll 1# (fdArg r) 0 25 0 s1 of
    (# s2, rc #) -> case closeFd r s2 of
      s3 -> case closeFd w s3 of
        s4 -> (# s4, rc #)

{-# NOINLINE armWriterSafe #-}
armWriterSafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armWriterSafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case fork# (writerChild w) s1 of
    (# s2, _tid #) -> case poll 1# (fdArg r) 0 500 0 s2 of
      (# s3, rc #) -> case closeFd r s3 of
        s4 -> case closeFd w s4 of
          s5 -> (# s5, rc #)

{-# NOINLINE armIsSockSafe #-}
armIsSockSafe :: State# RealWorld -> (# State# RealWorld, Int# #)
armIsSockSafe s0 = case openPipe s0 of
  (# s1, r, w #) -> case poll 1# (fdArg r) 0 0 1 s1 of
    (# s2, rc #) -> case closeFd r s2 of
      s3 -> case closeFd w s3 of
        s4 -> (# s4, rc #)

-- Fingerprint (frozen-spec prediction; the native capture is truth):
-- 0 -> 1, 1 -> 0, 2 -> -1, 3 -> 9, 4 -> 1, 5 -> 1, 6 -> 0,
-- 7 -> 1, 8 -> 0, 9 -> -1, 10 -> 9, 11 -> 1, 12 -> 0, 13 -> 1,
-- 14 -> 0, 15 -> DEF.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> runRW# armReadyUnsafe
  1# -> runRW# armEmptyUnsafe
  2# -> runRW# armClosedUnsafe
  3# -> runRW# armErrnoUnsafe
  4# -> runRW# armEofUnsafe
  5# -> runRW# armWriteUnsafe
  6# -> runRW# armIsSockUnsafe
  7# -> runRW# armReadySafe
  8# -> runRW# armEmptySafe
  9# -> runRW# armClosedSafe
  10# -> runRW# armErrnoSafe
  11# -> runRW# armEofSafe
  12# -> runRW# armTimeoutSafe
  13# -> runRW# armWriterSafe
  14# -> runRW# armIsSockSafe
  15# -> 987654321#
  _ -> 987654321#
