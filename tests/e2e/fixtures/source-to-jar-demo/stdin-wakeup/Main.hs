-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- | Packaged stdin-wakeup proof: the RDY marker is gated on an OBSERVED
-- fd-0 park, closing the scheduling-accept honest gap (feed-after-marker
-- without park-before-readiness) through the FROZEN @threadStatus#@
-- channel -- no new RTS interface.
--
-- Shape: main forks a reader child whose SOLE blocking operation is
-- @waitRead# 0#@, then polls @threadStatus#@ on the child's @ThreadId#@
-- until it observes @BlockedOnRead@ (status @3#@) and ONLY then emits
-- RDY on stderr; the host feeds one stdin byte only after RDY. The
-- child wakes, emits @wakeup:ok\n@ on stdout, and hands off over an
-- @MVar#@; main's @takeMVar#@ rendezvous keeps the program alive until
-- the full chain completes (exit 0 proves it).
--
-- Observation predicate: @st ==# 3#@ where @st@ is the status column of
-- @threadStatus#@ (pinned @rts/Constants.h@ @BlockedOnRead@; @ThreadOps@
-- maps the @FD_READ@ park edge to 3, while running \/ ready \/
-- detached-without-resource reads 0). @0#@ means "not yet" and re-polls
-- after @yield#@; any other code also re-polls (never gates). @yield#@
-- is scheduler cooperation only -- the marker is strictly gated on the
-- observed park state. No sleep, no timeout, no iteration cap anywhere
-- in this program.
--
-- Closed-world attribution (honest): status 3 means "blocked on a read
-- wait", not "blocked on fd 0" -- the fd-0 attribution holds because
-- this child performs no other wait (no NIO\/fdReady\/MVar\/delay path
-- is reachable here). EOF stdin would observe CONTINUE (never park),
-- so the host MUST hold a live pipe open; a bounded host-side wait
-- fails loudly instead of passing vacuously.
module Main where

import GHC.Exts (Addr#, Int#, MVar#, RealWorld, State#, ThreadId#, Word#, (==#),
  fork#, newMVar#, putMVar#, takeMVar#, threadStatus#, waitRead#, yield#)
import GHC.Internal.Types (IO (..), Int (..))

-- First foreign import: the emitted label is
-- ghczuwrapperZC0ZCmainZCMainZCwrite, byte-identical to the H1 allowlisted
-- capi-write shape (the scheduling-accept/mythreadid precedent). Source
-- order is load-bearing: the capi import stays first so its wrapper
-- index is 0 (stdout only; FdWrite refuses fd 2).
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

-- Second foreign import: the pinned errorBelch2 belch row, spelled
-- exactly as the library call sites (TopHandler.hs, Conc/Sync.hs):
-- ccall unsafe, the bare C symbol, (ADDR, ADDR, VOID) -> IO ().
-- ccall imports carry no ghc_wrapper index, so this cannot shift the
-- H1 label above.
foreign import ccall unsafe "HsBase.h errorBelch2" c_belch
  :: Addr# -> Addr# -> IO ()

-- | Stdout emission through the H1 row (fd 1, STATIC literals only).
{-# NOINLINE emit #-}
emit :: Addr# -> Word# -> State# RealWorld -> State# RealWorld
emit addr n s0 = case c_write 1# addr n of
  IO f -> case f s0 of
    (# s1, _ #) -> s1

-- | Stderr ready marker through the belch row (format, then message).
-- Wire bytes are the standard belch line @\<prog\>: RDY\n@; the host
-- scans stderr for the pinned @RDY\n@ bytes. Both literals carry
-- explicit NULs (the leg requires an observed terminator).
{-# NOINLINE emitReady #-}
emitReady :: State# RealWorld -> State# RealWorld
emitReady s0 = case c_belch "%s\0"# "RDY\0"# of
  IO f -> case f s0 of
    (# s1, _ #) -> s1

-- | Reader child: @waitRead# 0#@ is its SOLE blocking operation. On
-- wake it emits the wakeup bytes, then puts the handoff value (the
-- FdWaitEntry.forkRepro shape).
{-# NOINLINE readerChild #-}
readerChild :: MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
readerChild done s0 = case waitRead# 0# s0 of
  s1 -> case emit "wakeup:ok\n"# 10## s1 of
    s2 -> case putMVar# done (I# 6#) s2 of
      s3 -> (# s3, 0# #)

-- | Park gate: re-poll (yielding) until @threadStatus#@ reports
-- @BlockedOnRead@ (@3#@) for the child. @0#@ is running \/ ready \/
-- detached-without-resource (merely-not-scheduled reads @0#@, never
-- @3#@); only an exact @3#@ returns.
{-# NOINLINE awaitPark #-}
awaitPark :: ThreadId# -> State# RealWorld -> State# RealWorld
awaitPark tid s0 = case threadStatus# tid s0 of
  (# s1, st, _, _ #) -> case st ==# 3# of
    1# -> s1
    _ -> case yield# s1 of
      s2 -> awaitPark tid s2

-- | Main: fork the reader, gate RDY on its observed park, then
-- rendezvous over the MVar (the takeMVar keeps main -- and hence the
-- program -- alive until the child has woken AND emitted).
{-# NOINLINE prog #-}
prog :: State# RealWorld -> (# State# RealWorld, () #)
prog s0 = case newMVar# s0 of
  (# s1, done #) -> case fork# (readerChild done) s1 of
    (# s2, tid #) -> case awaitPark tid s2 of
      s3 -> case emitReady s3 of
        s4 -> case takeMVar# done s4 of
          (# s5, _ #) -> (# s5, () #)

main :: IO ()
main = IO prog
