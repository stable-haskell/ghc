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
-- * 'drainFd' never throws: refusals and mid-drain IO failures are
--   'Left' values, never exceptions.
-- * Reads use 'fdReadBuf' (exact octets, base + unix only); no
--   locale decoding is involved, so counts and content agree for
--   arbitrary byte values.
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
  , captureTotal
  , captureCapped
  , DrainOutcome (..)
  , drainFd
  ) where

import Control.Exception (SomeException, try)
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
-- @cap + drainBound + readChunkBytes@.
readChunkBytes :: Int
readChunkBytes = 4096

-- | Keep-prefix cap must lie in @[1, maxCapBytes]@. Zero is refused
-- (a zero cap keeps nothing yet still drains, a shape callers must
-- ask for explicitly via drain bound 0 is NOT the same thing: be
-- explicit, pass at least 1).
validateCap :: Int -> Either String Int
validateCap cap
  | cap < 1 =
      Left ("capture refused: cap bytes below 1: " ++ show cap)
  | cap > maxCapBytes =
      Left ("capture refused: cap bytes over cap 8388608: " ++ show cap)
  | otherwise = Right cap

-- | Drain bound must lie in @[0, maxDrainBytes]@. Zero means "keep
-- the prefix, consume nothing past it" (the fd is then NOT fully
-- drained: 'doEOF' reports that honestly).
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
data CaptureState = CaptureState
  { csCap :: Int
  , csKeptRev :: [Word8]
  , csKeptLen :: Int
  , csTotal :: Int
  }
  deriving (Eq, Show)

-- | Empty accumulator for a (validated) cap.
newCapture :: Int -> CaptureState
newCapture cap = CaptureState cap [] 0 0

-- | Offer one chunk. The kept prefix grows only to @cap@; the total
-- always grows by the full chunk length.
feedBytes :: CaptureState -> [Word8] -> CaptureState
feedBytes st chunk =
  let need = csCap st - csKeptLen st
      add = take need chunk
   in CaptureState
        { csCap = csCap st
        , csKeptRev = reverse add ++ csKeptRev st
        , csKeptLen = csKeptLen st + length add
        , csTotal = csTotal st + length chunk
        }

-- | Kept prefix in stream order (length always @<= cap@).
captureKept :: CaptureState -> [Word8]
captureKept st = reverse (csKeptRev st)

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
-- (the fd is NOT fully drained).
data DrainOutcome = DrainOutcome
  { doKept :: [Word8]
  , doTotal :: Int
  , doCapped :: Bool
  , doDrained :: Int
  , doEOF :: Bool
  , doHitDrainBound :: Bool
  }
  deriving (Eq, Show)

-- | Drain an output fd under @cap@ kept bytes and @drainBound@
-- discard bytes. Reads nothing on refusal ('Left'). Otherwise loops
-- 'fdReadBuf' until EOF (empty read) or the running total passes
-- @cap + drainBound@, then reports. Never throws.
drainFd :: Fd -> Int -> Int -> IO (Either String DrainOutcome)
drainFd fd cap drainBound =
  case validateCap cap of
    Left why -> return (Left why)
    Right vcap -> case validateDrainBound drainBound of
      Left why -> return (Left why)
      Right vdrain -> try (drainLoop (newCapture vcap) (vcap + vdrain) 0) >>= squash
  where
    squash :: Either SomeException DrainOutcome -> IO (Either String DrainOutcome)
    squash (Right outcome) = return (Right outcome)
    squash (Left err) = return (Left ("capture failed: " ++ show err))

    drainLoop :: CaptureState -> Int -> Int -> IO DrainOutcome
    drainLoop st0 bound consumed0 = allocaBytes readChunkBytes $ \buf -> go buf st0 consumed0
      where
        go :: Ptr Word8 -> CaptureState -> Int -> IO DrainOutcome
        go buf st consumed = do
          n <- fdReadBuf fd (castPtr buf) (fromIntegral readChunkBytes :: ByteCount)
          let got = fromIntegral n :: Int
          if got <= 0
            then return (finish st consumed True False)
            else do
              bytes <- peekArray got (castPtr buf)
              let st' = feedBytes st bytes
                  consumed' = consumed + got
              if consumed' > bound
                then return (finish st' consumed' False True)
                else go buf st' consumed'

    finish :: CaptureState -> Int -> Bool -> Bool -> DrainOutcome
    finish st consumed eof hitBound =
      let kept = captureKept st
       in DrainOutcome
            { doKept = kept
            , doTotal = consumed
            , doCapped = captureCapped st
            , doDrained = consumed - length kept
            , doEOF = eof
            , doHitDrainBound = hitBound
            }
