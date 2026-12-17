-- SPDX-License-Identifier: Apache-2.0
-- | Bounded child-output capture and draining seam.
--
-- Sibling to 'ProcAdapter' (retained lineage 957ef972\/686eb289),
-- which deliberately leaves child output capture out of scope: the
-- tool inherits this process's stdout\/stderr there. This module is
-- the standalone seam for callers that instead need a child's
-- output pipe consumed under a byte cap: the first @cap@ bytes are
-- kept, everything past the cap is still DRAINED (read and
-- discarded) up to a drain bound, so a large or chatty child can
-- never wedge its output pipe and stall forever against a reader
-- that stopped early.
--
-- Frozen-protocol honesty: this module invents no supervisor
-- protocol and touches no existing ownership\/cancel guarantee in
-- 'ProcAdapter'. It operates on an already-open output 'Fd' only
-- (typically the read end of a pipe whose write end a child holds);
-- spawning, signalling, and reaping stay wherever they already are.
--
-- Boundedness contract (every byte accounted for):
--
-- * The kept prefix never exceeds @cap@ ('captureKept' length @<=
--   cap@ on every path, pure and IO alike).
-- * Total bytes consumed from the fd never exceed
--   @cap + drainBound + readChunkBytes@ ('drainFd' stops at EOF or
--   as soon as the running total passes @cap + drainBound@).
-- * 'drainFd' never throws: validation refusals, mid-drain IO
--   failures, and asynchronous cancellation delivered to the
--   draining thread are all 'Left' 'CaptureFailure' values carrying
--   the bounded partial capture plus a reason -- never a bare
--   string, and never an escaping exception. Callers that need kill
--   semantics must supervise the draining thread externally.
-- * Every read forces the bounded accumulator state (strict fields,
--   forced lengths), so the discarded tail is released promptly each
--   iteration instead of piling up as thunks behind the kept
--   prefix. The final success and failure payloads are forced
--   inside the protected action, never as lazy values that blow up
--   in the caller.
-- * Reads use 'fdReadBuf' (exact octets, base + unix only); no
--   locale decoding is involved, so counts and content agree for
--   arbitrary byte values.
-- * A zero drain bound still performs reads until the running total
--   passes @cap@: up to @readChunkBytes@ past-cap bytes may be
--   consumed as overshoot before stopping with 'doHitDrainBound'
--   (the fd is then NOT fully drained).
--
-- Toolchain (same discipline as 'ProcAdapter'): pinned oracle GHC
-- @\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc@,
-- @ghc --make -Wall@, deps base + unix only, no handwritten FFI.
module Capture
  ( maxCapBytes
  , maxDrainBytes
  , readChunkBytes
  , validateCap
  , validateDrainBound
  , CaptureState
  , newCapture
  , feedBytes
  , captureKept
  , captureKeptLen
  , captureTotal
  , captureCapped
  , DrainOutcome (..)
  , CaptureFailure (..)
  , drainFd
  ) where

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'feedBytes' used to traverse every offered chunk three times
-- ('length add', 'length chunk', 'reverse add') and 'finish' then
-- re-scanned the whole kept prefix with 'length kept' to derive
-- 'doDrained'. Under a small cap with a chatty child that is one
-- O(chunk) triple scan per feed plus one O(cap) scan per outcome.
-- The B3 shape below folds each chunk once (reversed-add spine plus
-- both counts in a single strict left pass) and 'finish' reuses the
-- strict 'csKeptLen' counter instead of re-scanning the kept spine,
-- so draining is one pass per chunk plus O(1) per outcome. Same
-- kept bytes, same totals, same refusal text.

import Control.Exception (SomeException, catch, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, castPtr)
import System.Posix.IO (fdReadBuf)
import System.Posix.Types (ByteCount, Fd)

-- | Cap on kept-prefix bytes (8 MiB). Refusals above this keep a
-- single misconfigured caller from pinning unbounded memory.
maxCapBytes :: Int
maxCapBytes = 8 * 1024 * 1024

-- | Cap on the drain bound (64 MiB). Past @cap + drainBound@
-- consumed bytes 'drainFd' stops early ('doHitDrainBound') rather
-- than following an unbounded stream forever.
maxDrainBytes :: Int
maxDrainBytes = 64 * 1024 * 1024

-- | Single fd read size. Also the overshoot granularity: the total
-- consumed on the drain-bound path is at most
-- @cap + drainBound + readChunkBytes@. Even a zero drain bound may
-- consume up to @readChunkBytes@ past @cap@ (one overshoot read)
-- before stopping.
readChunkBytes :: Int
readChunkBytes = 4096

-- | Keep-prefix cap must lie in @[1, maxCapBytes]@. Zero is refused
-- (a zero cap keeps nothing yet still drains, a shape callers must
-- ask for explicitly: be explicit, pass at least 1).
validateCap :: Int -> Either String Int
validateCap cap
  | cap < 1 =
      Left ("capture refused: cap bytes below 1: " ++ show cap)
  | cap > maxCapBytes =
      Left ("capture refused: cap bytes over cap 8388608: " ++ show cap)
  | otherwise = Right cap

-- | Drain bound must lie in @[0, maxDrainBytes]@. Zero means "keep
-- the prefix, then stop at the first overshoot read": the loop still
-- reads until the running total passes @cap@, so up to
-- @readChunkBytes@ past-cap bytes may be consumed before stopping
-- with 'doHitDrainBound' (the fd is then NOT fully drained; 'doEOF'
-- reports that honestly).
validateDrainBound :: Int -> Either String Int
validateDrainBound bound
  | bound < 0 =
      Left ("capture refused: drain bound below 0: " ++ show bound)
  | bound > maxDrainBytes =
      Left ("capture refused: drain bound over cap 67108864: " ++ show bound)
  | otherwise = Right bound

-- | Pure capture accumulator. 'csKeptRev' holds the kept prefix
-- (first @cap@ stream bytes) in reverse for O(chunk) feeds;
-- 'csTotal' counts every stream byte offered, kept or discarded.
-- All fields are strict: 'feedBytes' forces the offered chunk's
-- spine (counting, then releasing the discarded tail) and the new
-- totals on every call, so feeding a multi-MiB stream under a small
-- cap retains only the kept prefix, never the discarded bytes.
data CaptureState = CaptureState
  { csCap :: !Int
  , csKeptRev :: ![Word8]
  , csKeptLen :: !Int
  , csTotal :: !Int
  }
  deriving (Eq, Show)

-- | Empty accumulator for a (validated) cap.
newCapture :: Int -> CaptureState
newCapture cap = CaptureState cap [] 0 0

-- | Offer one chunk. The kept prefix grows only to @cap@; the total
-- always grows by the full chunk length. One strict left pass folds
-- the chunk into the reversed-add spine plus both counts, so the
-- discarded surplus is released immediately: no thunk behind the
-- result references the discarded bytes.
-- See Note [B3 Prune Diag Perf].
feedBytes :: CaptureState -> [Word8] -> CaptureState
feedBytes st chunk =
  let need = csCap st - csKeptLen st
      (!revAdd, !addLen, !chunkLen) = foldChunk need chunk
      !keptLen' = csKeptLen st + addLen
      !total' = csTotal st + chunkLen
   in CaptureState (csCap st) (revAdd ++ csKeptRev st) keptLen' total'
  where
    -- Single strict pass: reversed kept-add spine, kept-add count,
    -- whole-chunk count. Stops extending the kept spine at @need@
    -- but keeps counting the discarded tail.
    foldChunk :: Int -> [Word8] -> ([Word8], Int, Int)
    foldChunk limit = go [] 0 0
      where
        go rev kept total [] = rev `seq` kept `seq` total `seq` (rev, kept, total)
        go rev kept total (byte : rest)
          | kept < limit = go (byte : rev) (kept + 1) (total + 1) rest
          | otherwise = go rev kept (total + 1) rest

-- | Kept prefix in stream order (length always @<= cap@).
captureKept :: CaptureState -> [Word8]
captureKept st = reverse (csKeptRev st)

-- | Kept-prefix length without re-scanning the kept spine.
-- See Note [B3 Prune Diag Perf].
captureKeptLen :: CaptureState -> Int
captureKeptLen = csKeptLen

-- | Every byte offered so far, kept or discarded.
captureTotal :: CaptureState -> Int
captureTotal = csTotal

-- | True once the stream exceeded the cap (@total > cap@; exactly
-- @total == cap@ is NOT capped -- the whole stream fit).
captureCapped :: CaptureState -> Bool
captureCapped st = csTotal st > csCap st

-- | What 'drainFd' consumed. 'doKept' is the first-@cap@-bytes
-- prefix (possibly short when the stream was short); 'doTotal' is
-- the exact byte count consumed from the fd; 'doDrained' is the
-- discarded tail (@doTotal - length doKept@); 'doEOF' means the fd
-- was read to EOF (fully drained, a follow-up read sees empty);
-- 'doHitDrainBound' means the run stopped early at the drain bound
-- (the fd is NOT fully drained). All fields are strict, and
-- 'doDrained' is computed from the kept spine, so a constructed
-- value holds no lazy pile behind it.
data DrainOutcome = DrainOutcome
  { doKept :: ![Word8]
  , doTotal :: !Int
  , doCapped :: !Bool
  , doDrained :: !Int
  , doEOF :: !Bool
  , doHitDrainBound :: !Bool
  }
  deriving (Eq, Show)

-- | What 'drainFd' reports on refusal or mid-drain failure.
-- 'cfPartial' is the bounded capture of every byte fully processed
-- before the failure (kept prefix @<= cap@; byte counts reflect
-- fully processed reads -- a failure inside one read may leave up to
-- @readChunkBytes@ consumed-but-uncounted bytes); 'cfReason' names
-- the refusal, IO error, or cancellation. Validation refusals carry
-- the empty outcome plus the refusal text.
data CaptureFailure = CaptureFailure
  { cfPartial :: !DrainOutcome
  , cfReason :: !String
  }
  deriving (Eq, Show)

-- | Build a success outcome from accumulator state. 'doDrained' comes
-- from the strict kept counter, never from a 'length' rescan of the
-- kept spine, so a constructed value holds no lazy pile behind it.
-- See Note [B3 Prune Diag Perf].
finish :: CaptureState -> Int -> Bool -> Bool -> DrainOutcome
finish st consumed eof hitBound =
  let kept = captureKept st
   in DrainOutcome
        { doKept = kept
        , doTotal = consumed
        , doCapped = captureCapped st
        , doDrained = consumed - csKeptLen st
        , doEOF = eof
        , doHitDrainBound = hitBound
        }

-- | Render an exception to a reason string.
renderReason :: SomeException -> String
renderReason = show

-- | Build a failure from pre-failure state, forcing the partial
-- outcome and the reason spine now (inside the protected action).
toFailure :: CaptureState -> Int -> String -> CaptureFailure
toFailure st consumed why =
  let !wlen = length why
      !partial = finish st consumed False False
   in wlen `seq` CaptureFailure partial why

-- | Drain an output fd under @cap@ kept bytes and @drainBound@
-- discard bytes. Reads nothing on refusal ('Left' with the empty
-- outcome). Otherwise loops 'fdReadBuf' until EOF (empty read) or
-- the running total passes @cap + drainBound@, then reports. Never
-- throws: read errors and cancellation delivered to the draining
-- thread become 'Left' 'CaptureFailure' with the bounded partial
-- capture consumed so far.
drainFd :: Fd -> Int -> Int -> IO (Either CaptureFailure DrainOutcome)
drainFd fd cap drainBound =
  case validateCap cap of
    Left why -> failure (newCapture 1) 0 why
    Right vcap -> case validateDrainBound drainBound of
      Left why -> failure (newCapture vcap) 0 why
      Right vdrain -> do
        -- The accumulator is published to an 'IORef' after every
        -- fully processed read, so a failure outside the per-read
        -- 'catch' (buffer peek, allocation) still reports the
        -- bounded partial capture instead of an empty fabrication.
        accRef <- newIORef (newCapture vcap, 0)
        er <- try (drainLoop accRef (vcap + vdrain))
        case er of
          Right (Right outcome) -> return (Right outcome)
          Right (Left captureFailure) -> return (Left captureFailure)
          Left err -> do
            (st, consumed) <- readIORef accRef
            failure st consumed (renderReason err)
  where
    -- Force records before Either wraps them: its payload fields are lazy.
    failure :: CaptureState -> Int -> String -> IO (Either CaptureFailure DrainOutcome)
    failure st consumed why = do
      let !result = toFailure st consumed why
      return (Left result)

    success :: CaptureState -> Int -> Bool -> Bool -> IO (Either CaptureFailure DrainOutcome)
    success st consumed eof hitBound = do
      let !result = finish st consumed eof hitBound
      return (Right result)

    drainLoop :: IORef (CaptureState, Int) -> Int -> IO (Either CaptureFailure DrainOutcome)
    drainLoop accRef bound = allocaBytes readChunkBytes $ \buf -> go buf
      where
        go :: Ptr Word8 -> IO (Either CaptureFailure DrainOutcome)
        go buf = do
          (st, consumed) <- readIORef accRef
          (do
            n <- fdReadBuf fd (castPtr buf) (fromIntegral readChunkBytes :: ByteCount)
            let got = fromIntegral n :: Int
            if got <= 0
              then success st consumed True False
              else do
                bytes <- peekArray got (castPtr buf)
                let !st' = feedBytes st bytes
                    !consumed' = consumed + got
                writeIORef accRef (st', consumed')
                if consumed' > bound
                  then success st' consumed' False True
                  else go buf)
            `catch` (\err -> failure st consumed (renderReason err))
