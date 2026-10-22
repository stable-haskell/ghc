{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- Goal 0031 S0 source preparation only. This fixture exercises the four
-- candidate managed-object labels through real primitive byte arrays. It is
-- not an applied hosted profile, a JVM implementation, or a lifetime proof.
-- The native payload oracle has a different pointer ABI and is deliberately
-- not used here.
module Main (main) where

import Control.Exception
  ( Exception (displayException)
  , SomeException
  , mask
  , throwIO
  , try
  )
import Control.Monad (unless)
import Data.Array.Byte (ByteArray (..), MutableByteArray (..))
import Data.Typeable (Typeable)
import GHC.Exts
  ( RealWorld
  , getSizeofMutableByteArray#
  , keepAlive#
  , newByteArray#
  , readWord8Array#
  , sizeofByteArray#
  , unsafeFreezeByteArray#
  , writeWord8Array#
  )
import GHC.Internal.Types (IO (..), Int (..))
import GHC.JVM.Internal.ManagedSpan (cCapture, cRealm, cRelease, cWriteback)
import GHC.Word (Word (..), Word8 (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- Sizes and spans are intentionally small, in bounds, and nonzero-offset.
sourceBytes :: [Word8]
sourceBytes = [0x10 .. 0x1b]

sourceOffset, spanLength, destinationOffset :: Int
sourceOffset = 2
spanLength = 6
destinationOffset = 5

sentinel :: Word8
sentinel = 0xee

expectedDestination :: [Word8]
expectedDestination =
  replicate destinationOffset sentinel
    ++ take spanLength (drop sourceOffset sourceBytes)
    ++ replicate (16 - destinationOffset - spanLength) sentinel

newBuffer :: Int -> IO (MutableByteArray RealWorld)
newBuffer (I# size#) = IO $ \state ->
  case newByteArray# size# state of
    (# state', bytes# #) -> (# state', MutableByteArray bytes# #)

writeByte :: MutableByteArray RealWorld -> Int -> Word8 -> IO ()
writeByte (MutableByteArray bytes#) (I# index#) (W8# value#) = IO $ \state ->
  case writeWord8Array# bytes# index# value# state of
    state' -> (# state', () #)

writeBytes :: MutableByteArray RealWorld -> [Word8] -> IO ()
writeBytes bytes = go 0
  where
    go _ [] = pure ()
    go index (value : rest) = do
      writeByte bytes index value
      go (index + 1) rest

readByte :: MutableByteArray RealWorld -> Int -> IO Word8
readByte (MutableByteArray bytes#) (I# index#) = IO $ \state ->
  case readWord8Array# bytes# index# state of
    (# state', value# #) -> (# state', W8# value# #)

readBytes :: MutableByteArray RealWorld -> Int -> IO [Word8]
readBytes bytes count = mapM (readByte bytes) [0 .. count - 1]

freezeBuffer :: MutableByteArray RealWorld -> IO ByteArray
freezeBuffer (MutableByteArray bytes#) = IO $ \state ->
  case unsafeFreezeByteArray# bytes# state of
    (# state', frozen# #) -> (# state', ByteArray frozen# #)

byteArraySize :: ByteArray -> Int
byteArraySize (ByteArray bytes#) = I# (sizeofByteArray# bytes#)

mutableSize :: MutableByteArray RealWorld -> IO Int
mutableSize (MutableByteArray bytes#) = IO $ \state ->
  case getSizeofMutableByteArray# bytes# state of
    (# state', size# #) -> (# state', I# size# #)

captureSpan :: ByteArray -> Int -> Int -> IO Word
captureSpan source@(ByteArray bytes#) (I# offset#) (I# length#) =
  IO $ \state -> case cCapture bytes# offset# length# of
    IO action# -> keepAlive# source state action#

writeBackSpan
  :: Word -> Word -> MutableByteArray RealWorld -> Int -> Int -> IO Int
writeBackSpan (W# realm#) (W# token#) destination@(MutableByteArray bytes#)
    (I# offset#) (I# length#) =
  IO $ \state -> case cWriteback realm# token# bytes# offset# length# of
    IO action# -> keepAlive# destination state action#

releaseSnapshot :: Word -> Word -> IO Int
releaseSnapshot (W# realm#) (W# token#) = cRelease realm# token#

check :: String -> Bool -> IO ()
check label holds = unless holds $ do
  hPutStrLn stderr ("FAIL: " ++ label)
  exitFailure

data SnapshotCleanupException = SnapshotCleanupException SomeException String
  deriving (Show, Typeable)

instance Exception SnapshotCleanupException where
  displayException (SnapshotCleanupException primary cleanupFailure) =
    "primary exception: " ++ displayException primary ++ "; snapshot cleanup failed: " ++ cleanupFailure

tryAny :: IO a -> IO (Either SomeException a)
tryAny = try

runWithSnapshotCleanup :: IO a -> IO Int -> IO a
runWithSnapshotCleanup action cleanup = do
  outcome <- tryAny action
  case outcome of
    Right value -> pure value
    Left primary -> do
      cleanupOutcome <- tryAny cleanup
      case cleanupOutcome of
        Right 0 -> throwIO primary
        Right status ->
          throwIO
            ( SnapshotCleanupException
                primary
                ("release returned status " ++ show status)
            )
        Left cleanupException ->
          throwIO
            ( SnapshotCleanupException
                primary
                (displayException cleanupException)
            )

main :: IO ()
main = do
  realm <- cRealm
  check "realm token is nonzero" (realm /= 0)

  sourceMutable <- newBuffer (length sourceBytes)
  writeBytes sourceMutable sourceBytes
  -- Freeze only after initialization. The source is never mutated again.
  source <- freezeBuffer sourceMutable
  destination <- newBuffer 16
  writeBytes destination (replicate 16 sentinel)
  let sourceSize = byteArraySize source
  destinationSize <- mutableSize destination
  check "primitive array sizes match the actual initialized buffers"
    (sourceSize == length sourceBytes && destinationSize == 16)

  -- Mask between successful capture and release so an async exception cannot
  -- strand the one-outstanding snapshot. The body itself remains interruptible.
  mask $ \restore -> do
    token <- captureSpan source sourceOffset spanLength
    check "capture token is nonzero" (token /= 0)
    let cleanup = releaseSnapshot realm token
    runWithSnapshotCleanup (restore (do
      before <- readBytes destination destinationSize
      mismatch <- writeBackSpan realm token destination destinationOffset (spanLength - 1)
      afterMismatch <- readBytes destination destinationSize
      check "in-bounds length mismatch is refused without changing destination"
        (mismatch == (-1) && afterMismatch == before)

      written <- writeBackSpan realm token destination destinationOffset spanLength
      afterWrite <- readBytes destination destinationSize
      check "nonzero-offset span copied with outside sentinels intact"
        (written == 0 && afterWrite == expectedDestination)
      pure ()
      )) cleanup
    released <- releaseSnapshot realm token
    check "release invalidates the captured snapshot" (released == 0)

    beforeStale <- readBytes destination destinationSize
    staleWrite <- writeBackSpan realm token destination destinationOffset spanLength
    afterStale <- readBytes destination destinationSize
    repeatedRelease <- releaseSnapshot realm token
    check "post-release writeback is stale and leaves bytes unchanged"
      (staleWrite == (-5) && afterStale == beforeStale)
    check "repeated release reports stale token" (repeatedRelease == (-1))

  putStrLn "S0 managed-span round trip OK"
